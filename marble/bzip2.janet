# bzip2 Compression Format
#
# bzip2 compresses data in blocks using this pipeline:
#   RLE1 → BWT → MTF → RLE2 → Huffman → bitstream
#
# Format structure:
#   Stream header: "BZh" + block_size_digit ('1'-'9')
#   One or more blocks:
#     Block header: 48-bit magic 0x314159265359, CRC32, BWT index
#     Symbol map, Huffman tables, compressed data
#   Stream trailer: 48-bit magic 0x177245385090, combined CRC32
#
# bzip2 uses MSB-first bit ordering.
#
# The alphabet for each block is:
#   Symbol 0: RUNA (used in RLE2 zero-run encoding)
#   Symbol 1: RUNB (used in RLE2 zero-run encoding)
#   Symbols 2..n+1: the n bytes that appear in the block (via symbol map)
#   Symbol n+2: EOB (end of block)
#
# For this PoC, we use a single Huffman table per block.

(import ./bitio)
(import ./huffman)
(import ./checksum/crc32)
(import ./rle)
(import ./mtf)
(import ./bwt)

(def- block-magic @[0x31 0x41 0x59 0x26 0x53 0x59])
(def- stream-end-magic @[0x17 0x72 0x45 0x38 0x50 0x90])

(defn- write-48bit [writer bytes]
  (each b bytes (bitio/write-bits writer b 8)))

(defn- read-48bit [reader]
  (def r @[])
  (for _ 0 6 (array/push r (bitio/read-bits reader 8)))
  r)

(defn- bytes-eq [a b]
  (and (= (length a) (length b))
       (do (var eq true)
           (for i 0 (length a)
             (when (not= (get a i) (get b i))
               (set eq false)))
           eq)))

(defn- rotate-crc [combined block-crc]
  "Update combined CRC with a new block CRC (left-rotate-1 then XOR)."
  (def c (int/to-number combined))
  (def rotated (+ (* (% c 2147483648) 2)
                   (if (>= c 2147483648) 1 0)))
  (bxor (int/u64 (% rotated 4294967296)) block-crc))

# --- Compression ---

(defn compress
  "Compress data in bzip2 format.
   block-size is 1-9 (x 100KB), default 9."
  [data &opt block-size]
  (default block-size 9)
  (def writer (bitio/make-writer @"" :msb))

  # Stream header
  (each ch [0x42 0x5A 0x68]  # "BZh"
    (bitio/write-bits writer ch 8))
  (bitio/write-bits writer (+ 0x30 block-size) 8)

  (var combined-crc (int/u64 0))
  (var pos 0)
  (def block-bytes (* block-size 100000))

  (while (<= pos (length data))
    (def end (min (+ pos block-bytes) (length data)))
    (when (and (= pos end) (> pos 0)) (break))
    (def block (buffer/slice data pos end))
    (set pos end)
    (when (and (= (length block) 0) (> end 0)) (break))

    # CRC32 of uncompressed block
    (def block-crc (crc32/bz2-crc32 block))
    (set combined-crc (rotate-crc combined-crc block-crc))

    # Forward pipeline: RLE1 → BWT → MTF → RLE2
    (def rle1-out (rle/rle1-encode block))
    (def bwt-result (bwt/forward rle1-out))

    # Determine which bytes are used (for the symbol map)
    (def used-set (array/new-filled 256 false))
    (each b (bwt-result :data)
      (put used-set b true))
    (def used-list @[])
    (for i 0 256
      (when (get used-set i) (array/push used-list i)))

    (def mtf-out (mtf/encode (bwt-result :data) used-list))
    (def rle2-out (rle/rle2-encode mtf-out))

    # alpha-size: RUNA + RUNB + n_used_bytes + EOB
    (def n-used (length used-list))
    (def alpha-size (+ n-used 2))  # RUNA, RUNB, byte0, byte1, ..., EOB
    # Actually: symbols 0=RUNA, 1=RUNB, 2..n-used+1=bytes, n-used+2=EOB
    # Wait, the MTF output values range 0..n-used-1. After RLE2 encoding,
    # RUNA/RUNB encode runs of zero; non-zero values are shifted by +1.
    # In the bzip2 bitstream alphabet:
    #   0 = RUNA, 1 = RUNB, 2 = MTF value 1, 3 = MTF value 2, ...
    #   n-used+1 = MTF value n-used-1, n-used+2 = EOB
    # But our rle2-encode already produces a byte stream where 0/1 encode
    # zero runs and values >= 2 are MTF+2. We need to map correctly.

    # Build frequency table for Huffman
    # Every symbol in the alphabet must have a code (freq >= 1).
    (def eob-sym (+ n-used 1))
    (def huff-alpha (+ eob-sym 1))
    (def freqs (array/new-filled huff-alpha 1))  # start at 1 to ensure all symbols get codes
    (each b rle2-out
      (when (< b huff-alpha)
        (put freqs b (+ (get freqs b) 1))))

    # Build Huffman codes (max 20 bits for bzip2)
    (def code-lengths (huffman/build-from-freqs freqs 20))
    (def canon (huffman/build-canonical-codes code-lengths))
    (def codes (canon :codes))
    (def lens (canon :lengths))

    # --- Write block ---
    (write-48bit writer block-magic)

    # CRC32 (big-endian, split into two 16-bit writes to avoid overflow)
    (def crc-num (int/to-number block-crc))
    (def crc-hi (math/floor (/ crc-num 65536)))
    (def crc-lo (% crc-num 65536))
    (bitio/write-bits writer (math/floor crc-hi) 16)
    (bitio/write-bits writer (math/floor crc-lo) 16)

    # Randomized flag
    (bitio/write-bits writer 0 1)

    # BWT original pointer
    (bitio/write-bits writer (bwt-result :index) 24)

    # Symbol map: 16 groups of 16
    (def group-present (array/new-filled 16 false))
    (each b used-list
      (put group-present (brshift b 4) true))
    (for i 0 16
      (bitio/write-bits writer (if (get group-present i) 1 0) 1))
    (for i 0 16
      (when (get group-present i)
        (for j 0 16
          (def bv (bor (blshift i 4) j))
          (bitio/write-bits writer (if (get used-set bv) 1 0) 1))))

    # Number of Huffman tables (2 — bzip2 spec requires at least 2)
    # We use two identical tables; all selectors pick table 0.
    (bitio/write-bits writer 2 3)

    # Number of selectors
    (def n-selectors (max 1 (math/ceil (/ (+ (length rle2-out) 1) 50))))
    (bitio/write-bits writer n-selectors 15)

    # Selectors: table index 0 for every group, encoded as MTF'd unary.
    # Since there are 2 tables and we always use table 0, the MTF list
    # starts as [0,1] and the selector 0 encodes as unary 0 (one '0' bit).
    (for _ 0 n-selectors
      (bitio/write-bits writer 0 1))

    # Huffman code lengths (delta encoded) — write twice (two identical tables)
    (for _ 0 2
      (bitio/write-bits writer (get lens 0) 5)
      (var current-len (get lens 0))
      (for i 0 huff-alpha
        (def target (get lens i))
        (while (not= current-len target)
          (bitio/write-bits writer 1 1)
          (if (< current-len target)
            (do (bitio/write-bits writer 0 1) (++ current-len))
            (do (bitio/write-bits writer 1 1) (-- current-len))))
        (bitio/write-bits writer 0 1)))

    # Compressed data
    (each b rle2-out
      (huffman/encode-one writer b codes lens))

    # EOB
    (huffman/encode-one writer eob-sym codes lens)

    # Handle empty block edge case
    (when (= (length block) 0) (break)))

  # Stream trailer
  (write-48bit writer stream-end-magic)
  (def cc (int/to-number combined-crc))
  (bitio/write-bits writer (math/floor (/ cc 65536)) 16)
  (bitio/write-bits writer (math/floor (% cc 65536)) 16)

  (bitio/flush-writer writer))

# --- Decompression ---

(defn decompress
  "Decompress bzip2 data. Returns the decompressed buffer."
  [data]
  (def reader (bitio/make-reader data :msb))
  (def output @"")

  # Stream header
  (assert (= (bitio/read-bits reader 8) 0x42) "not bzip2")  # B
  (assert (= (bitio/read-bits reader 8) 0x5A) "not bzip2")  # Z
  (assert (= (bitio/read-bits reader 8) 0x68) "not bzip2")  # h
  (def bsd (bitio/read-bits reader 8))

  (var combined-crc (int/u64 0))

  (while true
    (def magic (read-48bit reader))

    (if (bytes-eq magic stream-end-magic)
      (do
        (bitio/read-bits reader 16)  # combined CRC hi
        (bitio/read-bits reader 16)  # combined CRC lo
        (break))

      (do
        (assert (bytes-eq magic block-magic) "bad block magic")

        # Block CRC
        (def crc-hi (bitio/read-bits reader 16))
        (def crc-lo (bitio/read-bits reader 16))

        # Randomized flag
        (bitio/read-bits reader 1)

        # BWT pointer
        (def bwt-index (bitio/read-bits reader 24))

        # Symbol map
        (def used-list @[])
        (def group-bits @[])
        (for i 0 16
          (array/push group-bits (= 1 (bitio/read-bits reader 1))))
        (for i 0 16
          (when (get group-bits i)
            (for j 0 16
              (when (= 1 (bitio/read-bits reader 1))
                (array/push used-list (bor (blshift i 4) j))))))

        (def n-used (length used-list))
        (def eob-sym (+ n-used 1))
        (def huff-alpha (+ eob-sym 1))

        # Number of tables
        (def n-tables (bitio/read-bits reader 3))

        # Number of selectors
        (def n-selectors (bitio/read-bits reader 15))

        # Read selectors (unary coded, then MTF decoded)
        (def selectors @[])
        (for _ 0 n-selectors
          (var s 0)
          (while (= 1 (bitio/read-bits reader 1))
            (++ s))
          (array/push selectors s))

        # Undo selector MTF
        (def sel-list (array/new n-tables))
        (for i 0 n-tables (array/push sel-list i))
        (for i 0 n-selectors
          (def idx (get selectors i))
          (def val (get sel-list idx))
          (loop [j :down-to [idx 1]]
            (put sel-list j (get sel-list (- j 1))))
          (put sel-list 0 val)
          (put selectors i val))

        # Read Huffman code lengths for each table (delta encoded)
        (def tables @[])
        (for _ 0 n-tables
          (def cl (array/new-filled huff-alpha 0))
          (var current-len (bitio/read-bits reader 5))
          (for i 0 huff-alpha
            (while true
              (def bit (bitio/read-bits reader 1))
              (if (= bit 0)
                (break)
                (let [dir (bitio/read-bits reader 1)]
                  (if (= dir 0)
                    (++ current-len)
                    (-- current-len)))))
            (put cl i current-len))
          (array/push tables cl))

        # Build decode trees for each table
        (def trees (map huffman/build-decode-table tables))

        # Decode symbols using selector-chosen tables (50 symbols per group)
        (def rle2-data @[])
        (var sym-idx 0)
        (var sel-idx 0)
        (while true
          (def tree (get trees (get selectors (min sel-idx (- n-selectors 1)))))
          (def sym (huffman/decode-one reader tree))
          (when (= sym eob-sym) (break))
          (array/push rle2-data sym)
          (++ sym-idx)
          (when (= 0 (% sym-idx 50))
            (++ sel-idx)))

        # Reverse pipeline: RLE2 → MTF → BWT → RLE1
        (def mtf-data (rle/rle2-decode rle2-data))
        (def bwt-data (mtf/decode mtf-data used-list))
        (def rle1-data (bwt/inverse bwt-data bwt-index))
        (def block-out (rle/rle1-decode rle1-data))

        (set combined-crc (rotate-crc combined-crc (crc32/bz2-crc32 block-out)))
        (buffer/push output block-out))))

  output)
