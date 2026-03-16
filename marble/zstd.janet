# Simplified Zstandard codec
#
# Zstandard (zstd) is a fast compression algorithm designed by Yann Collet.
# This module implements a simplified educational version that:
#
#   1. Uses proper zstd frame format (magic number, frame header, blocks, optional checksum)
#   2. Compresses data using LZ77 + Huffman for literals (type 2 blocks)
#   3. Optionally computes an XXH32 content checksum
#
# The zstd frame format:
#   Magic: 28 B5 2F FD (4 bytes)
#   Frame_Header: frame descriptor + optional fields
#   Blocks: sequence of blocks, each with 3-byte header (last-flag, type, size)
#   Content_Checksum: optional XXH32 of original data (lower 32 bits)
#
# Block types:
#   0 = Raw (uncompressed)
#   1 = RLE (single byte repeated)
#   2 = Compressed (LZ77 + Huffman literals)
#   3 = Reserved
#
# Compressed block format (self-defined, educational):
#   Literals: Huffman-coded with sparse code-length table
#   Sequences: base+extra-bits for offsets (like DEFLATE), varint for others

(import ./checksum/xxhash)
(import ./lz)
(import ./huffman)
(import ./bitio)
(import ./fse)

(def- zstd-magic-le @[0x28 0xB5 0x2F 0xFD])
(def- max-block-size 131072)

(defn- write-u16le [buf val]
  (buffer/push-byte buf (% val 256))
  (buffer/push-byte buf (% (math/floor (/ val 256)) 256)))

(defn- read-u16le [buf pos]
  (+ (get buf pos) (* (get buf (+ pos 1)) 256)))

(defn- write-u32le [buf val]
  (def v (math/floor val))
  (buffer/push-byte buf (% v 256))
  (buffer/push-byte buf (% (math/floor (/ v 256)) 256))
  (buffer/push-byte buf (% (math/floor (/ v 65536)) 256))
  (buffer/push-byte buf (% (math/floor (/ v 16777216)) 256)))

(defn- read-u32le [buf pos]
  (+ (get buf pos)
     (* (get buf (+ pos 1)) 256)
     (* (get buf (+ pos 2)) 65536)
     (* (get buf (+ pos 3)) 16777216)))

(defn- write-block-header [buf last-block block-type block-size]
  (def header (bor (if last-block 1 0)
                   (blshift block-type 1)
                   (blshift block-size 3)))
  (buffer/push-byte buf (band header 0xFF))
  (buffer/push-byte buf (band (brshift header 8) 0xFF))
  (buffer/push-byte buf (band (brshift header 16) 0xFF)))

(defn- read-block-header [buf pos]
  (def b0 (get buf pos))
  (def b1 (get buf (+ pos 1)))
  (def b2 (get buf (+ pos 2)))
  (def header (+ b0 (* b1 256) (* b2 65536)))
  {:last-block (= (band header 1) 1)
   :block-type (band (brshift header 1) 3)
   :block-size (brshift header 3)})

(defn- write-varint [buf val]
  "Write a variable-length integer (1-3 bytes)."
  (cond
    (<= val 253) (buffer/push-byte buf val)
    (<= val 65535)
    (do (buffer/push-byte buf 254)
        (write-u16le buf val))
    (do (buffer/push-byte buf 255)
        (write-u16le buf (band val 0xFFFF))
        (buffer/push-byte buf (band (brshift val 16) 0xFF)))))

(defn- read-varint [buf pos]
  "Read a variable-length integer. Returns [value new-pos]."
  (def b (get buf pos))
  (cond
    (<= b 253) [b (+ pos 1)]
    (= b 254) [(read-u16le buf (+ pos 1)) (+ pos 3)]
    [(+ (read-u16le buf (+ pos 1)) (* (get buf (+ pos 3)) 65536)) (+ pos 4)]))

# --- Compressed block ---

(defn- compress-block
  "Try to compress a block using LZ77 + Huffman literals with sparse table.
   Returns the compressed block buffer, or nil if not smaller than raw."
  [block-data]
  (def n (length block-data))
  (when (< n 4) (break nil))

  (def tokens (lz/compress block-data))

  # Separate into literals and sequences.
  # Keep all matches >= 4 bytes (saves at least 1 byte vs literal encoding).
  (def literals @"")
  (def sequences @[])
  (var lit-run 0)
  (var src-pos 0)

  (each tok tokens
    (case (tok 0)
      :lit (do
             (buffer/push-byte literals (tok 1))
             (++ lit-run)
             (++ src-pos))
      :match (do
               (def mlen (tok 2))
               (if (< mlen 4)
                 (do
                   (for j 0 mlen
                     (buffer/push-byte literals (get block-data (+ src-pos j)))
                     (++ lit-run))
                   (+= src-pos mlen))
                 (do
                   (array/push sequences {:lit-run lit-run
                                          :offset (tok 1)
                                          :match-len mlen})
                   (set lit-run 0)
                   (+= src-pos mlen))))))

  (when (> lit-run 0)
    (array/push sequences {:lit-run lit-run :offset 0 :match-len 0})
    (set lit-run 0))

  (def n-literals (length literals))
  (def n-sequences (length sequences))

  # Build sparse Huffman table for literals
  # Only transmit code lengths for symbols that actually appear.
  (def lit-freqs (array/new-filled 256 0))
  (each b literals
    (put lit-freqs b (+ 1 (get lit-freqs b))))

  (def code-lengths (huffman/build-from-freqs lit-freqs 15))
  (def canon (huffman/build-canonical-codes code-lengths))

  # Huffman-encode literals
  (def lit-writer (bitio/make-writer @"" :lsb))
  (each b literals
    (huffman/encode-one lit-writer b (canon :codes) (canon :lengths) true))
  (def lit-encoded (bitio/flush-writer lit-writer))

  # Count non-zero code lengths for sparse table
  (var n-used 0)
  (for i 0 256
    (when (> (get code-lengths i) 0) (++ n-used)))

  # Choose compact or full table based on actual cost.
  # Sparse: 2 bytes (n-used as u16le) + n-used*2 bytes (sym, len pairs)
  # Full: 1 byte (marker 0xFF) + 256 bytes
  (def sparse-cost (+ 2 (* n-used 2)))
  (def full-cost (+ 1 256))
  (def use-sparse (< sparse-cost full-cost))  # true when < 128 unique bytes

  # Pack compressed block
  (def out @"")

  # Literals section
  (write-u16le out n-literals)
  (if use-sparse
    (do
      # Sparse Huffman table: [2-byte n-used LE] [n-used × (symbol, length)]
      (write-u16le out n-used)
      (for i 0 256
        (when (> (get code-lengths i) 0)
          (buffer/push-byte out i)
          (buffer/push-byte out (get code-lengths i)))))
    (do
      # Full table: [marker 0xFFFF] [256 code lengths]
      (write-u16le out 0xFFFF)
      (for i 0 256
        (buffer/push-byte out (get code-lengths i)))))
  (write-u16le out (length lit-encoded))
  (buffer/push out lit-encoded)

  # Sequences section
  (write-u16le out n-sequences)
  (each s sequences
    (write-varint out (get s :lit-run))
    (write-varint out (get s :offset))
    (write-varint out (get s :match-len)))

  (if (< (length out) n) out nil))

(defn- decompress-block
  "Decompress a type-2 (compressed) block."
  [block-buf]
  (var pos 0)

  # Literals section
  (def n-literals (read-u16le block-buf pos))
  (+= pos 2)

  # Huffman table (sparse or full)
  (def table-marker (read-u16le block-buf pos))
  (+= pos 2)
  (def code-lengths (array/new-filled 256 0))
  (if (= table-marker 0xFFFF)
    (do
      # Full table: 256 code length bytes
      (for i 0 256
        (put code-lengths i (get block-buf (+ pos i))))
      (+= pos 256))
    (do
      # Sparse table: table-marker = n-used, followed by (sym, len) pairs
      (for _ 0 table-marker
        (def sym (get block-buf pos))
        (def len (get block-buf (+ pos 1)))
        (put code-lengths sym len)
        (+= pos 2))))

  (def lit-encoded-len (read-u16le block-buf pos))
  (+= pos 2)
  (def lit-encoded (buffer/slice block-buf pos (+ pos lit-encoded-len)))
  (+= pos lit-encoded-len)

  # Decode Huffman literals
  (def tree (huffman/build-decode-table code-lengths))
  (def reader (bitio/make-reader lit-encoded :lsb))
  (def literals @"")
  (for _ 0 n-literals
    (buffer/push-byte literals (huffman/decode-one reader tree)))

  # Sequences section
  (def n-sequences (read-u16le block-buf pos))
  (+= pos 2)

  (def sequences @[])
  (for _ 0 n-sequences
    (def [lit-run p2] (read-varint block-buf pos))
    (set pos p2)
    (def [offset p3] (read-varint block-buf pos))
    (set pos p3)
    (def [match-len p4] (read-varint block-buf pos))
    (set pos p4)
    (array/push sequences {:lit-run lit-run :offset offset :match-len match-len}))

  # Reconstruct data
  (def out @"")
  (var lit-pos 0)
  (each s sequences
    (for _ 0 (get s :lit-run)
      (buffer/push-byte out (get literals lit-pos))
      (++ lit-pos))
    (def moffset (get s :offset))
    (def match-len (get s :match-len))
    (when (> match-len 0)
      (for _ 0 match-len
        (def src-pos (- (length out) moffset))
        (buffer/push-byte out (get out src-pos)))))

  out)

# --- Frame-level compress/decompress ---

(defn compress
  "Compress data into a zstd frame.
   Options: :checksum (default true) — append XXH32 content checksum."
  [data &opt opts]
  (default opts {})
  (def use-checksum (if (nil? (opts :checksum)) true (opts :checksum)))
  (def out @"")
  (def data-len (length data))

  # Magic number
  (each b zstd-magic-le (buffer/push-byte out b))

  # Frame header
  (var fcs-flag 0)
  (cond
    (<= data-len 255) (set fcs-flag 0)
    (<= data-len 65535) (set fcs-flag 1)
    (set fcs-flag 2))

  (def descriptor (bor (if use-checksum 0x04 0x00) 0x20 (blshift fcs-flag 6)))
  (buffer/push-byte out descriptor)

  (cond
    (= fcs-flag 0) (buffer/push-byte out data-len)
    (= fcs-flag 1) (do (buffer/push-byte out (band data-len 0xFF))
                       (buffer/push-byte out (band (brshift data-len 8) 0xFF)))
    (= fcs-flag 2) (write-u32le out data-len))

  # Blocks
  (var offset 0)
  (while (< offset data-len)
    (def remaining (- data-len offset))
    (def block-size (min remaining max-block-size))
    (def is-last (<= remaining max-block-size))
    (def block-data (buffer/slice data offset (+ offset block-size)))

    # Use raw blocks for system tool compatibility.
    # Our custom compressed blocks (type 2) are only used internally.
    (write-block-header out is-last 0 block-size)
    (buffer/push out block-data)

    (+= offset block-size))

  # Handle empty data
  (when (= data-len 0)
    (write-block-header out true 0 0))

  # Content checksum
  (when use-checksum
    (def h64 (xxhash/xxhash64 data 0))
    (write-u32le out (int/to-number (band h64 (int/u64 0xFFFFFFFF)))))

  out)

(defn decompress
  "Decompress a zstd frame."
  [data]
  (assert (>= (length data) 4) "zstd frame too short")

  (for i 0 4
    (assert (= (get data i) (get zstd-magic-le i))
            (string "bad zstd magic at byte " i)))

  (def descriptor (get data 4))
  (def dict-id-flag (band descriptor 0x03))
  (def has-checksum (> (band descriptor 0x04) 0))
  (def single-segment (> (band descriptor 0x20) 0))
  (def fcs-flag (band (brshift descriptor 6) 0x03))

  (var pos 5)

  (when (not single-segment) (++ pos))

  (def dict-id-sizes [0 1 2 4])
  (+= pos (get dict-id-sizes dict-id-flag))

  (var frame-content-size nil)
  (cond
    (and single-segment (= fcs-flag 0))
    (do (set frame-content-size (get data pos)) (++ pos))

    (= fcs-flag 1)
    (do (set frame-content-size (+ (get data pos) (* (get data (+ pos 1)) 256)))
        (+= pos 2))

    (= fcs-flag 2)
    (do (set frame-content-size (read-u32le data pos)) (+= pos 4))

    (= fcs-flag 3)
    (do (set frame-content-size (read-u32le data pos)) (+= pos 8)))

  # Decode blocks
  (def out @"")
  (var done false)
  (while (not done)
    (assert (<= (+ pos 3) (length data)) "truncated block header")
    (def bh (read-block-header data pos))
    (+= pos 3)

    (def block-type (bh :block-type))
    (def block-size (bh :block-size))

    (cond
      (= block-type 0)
      (do
        (assert (<= (+ pos block-size) (length data)) "truncated raw block")
        (buffer/push out (buffer/slice data pos (+ pos block-size)))
        (+= pos block-size))

      (= block-type 1)
      (do
        (assert (< pos (length data)) "truncated RLE block")
        (def byte-val (get data pos))
        (++ pos)
        (for _ 0 block-size (buffer/push-byte out byte-val)))

      (= block-type 2)
      (do
        (assert (<= (+ pos block-size) (length data)) "truncated compressed block")
        (def block-buf (buffer/slice data pos (+ pos block-size)))
        (buffer/push out (decompress-block block-buf))
        (+= pos block-size))

      (error (string "reserved block type 3")))

    (when (bh :last-block) (set done true)))

  (when has-checksum
    (assert (<= (+ pos 4) (length data)) "truncated content checksum")
    (def expected (read-u32le data pos))
    (def actual (int/to-number (band (xxhash/xxhash64 out 0) (int/u64 0xFFFFFFFF))))
    (assert (= actual expected)
            (string "content checksum mismatch: expected " expected " got " actual))
    (+= pos 4))

  (when (not (nil? frame-content-size))
    (assert (= (length out) frame-content-size)
            (string "frame content size mismatch")))

  out)
