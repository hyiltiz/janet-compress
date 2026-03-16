# xz Format
#
# xz is a container format that wraps LZMA2-compressed data with
# integrity checks (CRC32/CRC64) and seeking support.
#
# Stream layout:
#   Stream Header (12 bytes): magic + stream flags + CRC32
#   Block: block header (filter=LZMA2) + LZMA2 data + check
#   Index: record count + (unpadded size, uncompressed size) + CRC32
#   Stream Footer (12 bytes): CRC32 + backward size + stream flags + magic
#
# LZMA2 chunk types (control byte):
#   0x00 = end of LZMA2 stream
#   0x01 = uncompressed, dictionary reset
#   0x02 = uncompressed, no dictionary reset
#   0x80-0xBF = LZMA compressed chunk (various reset options)
#
# For system interoperability we encode data using LZMA2 uncompressed
# chunks, which any conformant xz decoder can read.

(import ./checksum/crc32)
(import ./checksum/crc64)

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

(defn- write-multibyte [buf val]
  (var v val)
  (while true
    (if (< v 0x80)
      (do (buffer/push-byte buf v) (break))
      (do (buffer/push-byte buf (bor (band v 0x7F) 0x80))
          (set v (brshift v 7))))))

(defn- read-multibyte [buf pos]
  (var v 0)
  (var shift 0)
  (var p pos)
  (while true
    (def b (get buf p))
    (set v (bor v (blshift (band b 0x7F) shift)))
    (++ p)
    (when (= (band b 0x80) 0) (break))
    (+= shift 7))
  [v p])

(defn- pad-to-4 [buf]
  (while (not= (% (length buf) 4) 0)
    (buffer/push-byte buf 0)))

(defn- lzma2-encode
  "Encode data as an LZMA2 stream using uncompressed chunks.
   Each chunk: [control=0x01] [2-byte size-1 BE] [data]
   End: [0x00].
   Max chunk size is 65536 bytes."
  [data]
  (def out @"")
  (var offset 0)
  (def n (length data))
  (while (< offset n)
    (def remaining (- n offset))
    (def chunk-size (min remaining 65536))
    # Control byte: 0x01 = uncompressed, dictionary reset (first chunk)
    # or 0x02 = uncompressed, no reset (subsequent)
    (buffer/push-byte out (if (= offset 0) 0x01 0x02))
    # Size as 2-byte big-endian (size - 1)
    (def sz (- chunk-size 1))
    (buffer/push-byte out (math/floor (/ sz 256)))
    (buffer/push-byte out (% sz 256))
    # Data
    (buffer/push out (buffer/slice data offset (+ offset chunk-size)))
    (+= offset chunk-size))
  # End marker
  (buffer/push-byte out 0x00)
  out)

(defn- lzma2-decode
  "Decode an LZMA2 stream. Returns the decompressed buffer."
  [data pos len]
  (def out @"")
  (def end (+ pos len))
  (var p pos)
  (while (< p end)
    (def control (get data p))
    (++ p)
    (cond
      (= control 0x00) (break)  # end marker

      (or (= control 0x01) (= control 0x02))
      (do
        # Uncompressed chunk
        (def sz (+ (* (get data p) 256) (get data (+ p 1)) 1))
        (+= p 2)
        (buffer/push out (buffer/slice data p (+ p sz)))
        (+= p sz))

      # LZMA compressed chunk (0x80-0xBF): not supported
      (error (string "LZMA2 compressed chunks not supported (control=" control ")"))))
  out)

(defn compress
  "Compress data in xz format. Returns a buffer.
   Uses LZMA2 uncompressed chunks for system interoperability."
  [data]
  (def out @"")

  # --- Stream Header ---
  (each b [0xFD 0x37 0x7A 0x58 0x5A 0x00]
    (buffer/push-byte out b))
  (def stream-flags @"\x00\x04")  # check=CRC64
  (buffer/push out stream-flags)
  (write-u32le out (int/to-number (crc32/crc32 stream-flags)))

  # --- Block ---
  (def lzma2-data (lzma2-encode data))

  # Block header: filter=LZMA2 (0x21), with compressed+uncompressed sizes
  (def block-hdr @"")
  # Block flags: 1 filter (bits 0-1 = 0), has compressed size (bit 6), has uncompressed size (bit 7)
  (buffer/push-byte block-hdr 0xC0)
  (write-multibyte block-hdr (length lzma2-data))  # compressed size
  (write-multibyte block-hdr (length data))         # uncompressed size
  (write-multibyte block-hdr 0x21)   # filter ID = LZMA2
  (write-multibyte block-hdr 1)      # properties size = 1
  (buffer/push-byte block-hdr 0x16)  # dict size property (8MB)

  # Pad to multiple of 4
  (def hdr-content-len (length block-hdr))
  (def hdr-total (+ 1 hdr-content-len 4))
  (def hdr-padded (* (math/ceil (/ hdr-total 4)) 4))
  (for _ 0 (- hdr-padded hdr-total)
    (buffer/push-byte block-hdr 0))

  # Write: size-byte, header content, CRC32
  (def size-byte (- (math/floor (/ hdr-padded 4)) 1))
  (buffer/push-byte out size-byte)
  (buffer/push out block-hdr)
  (def hdr-for-crc @"")
  (buffer/push-byte hdr-for-crc size-byte)
  (buffer/push hdr-for-crc block-hdr)
  (write-u32le out (int/to-number (crc32/crc32 hdr-for-crc)))

  # LZMA2 data
  (def block-data-start (length out))
  (buffer/push out lzma2-data)

  # Block padding: align compressed data to 4-byte boundary BEFORE check
  (pad-to-4 out)

  # CRC64 check of uncompressed data (8 LE bytes)
  (def crc (crc64/crc64 data))
  (var cval crc)
  (for _ 0 8
    (buffer/push-byte out (int/to-number (band cval (int/u64 0xFF))))
    (set cval (brshift cval 8)))

  # --- Index ---
  (def index-buf @"")
  (buffer/push-byte index-buf 0x00)  # index indicator
  (write-multibyte index-buf 1)       # 1 record
  (def unpadded-size (+ hdr-padded (length lzma2-data) 8))
  (write-multibyte index-buf unpadded-size)
  (write-multibyte index-buf (length data))
  (while (not= (% (length index-buf) 4) 0)
    (buffer/push-byte index-buf 0))
  (buffer/push out index-buf)
  (write-u32le out (int/to-number (crc32/crc32 index-buf)))

  (def index-size (+ (length index-buf) 4))

  # --- Stream Footer ---
  (def footer-fields @"")
  (def backward-size (- (math/floor (/ index-size 4)) 1))
  (write-u32le footer-fields backward-size)
  (buffer/push footer-fields stream-flags)
  (write-u32le out (int/to-number (crc32/crc32 footer-fields)))
  (buffer/push out footer-fields)
  (buffer/push-byte out 0x59)
  (buffer/push-byte out 0x5A)

  out)

(defn decompress
  "Decompress xz format data. Returns the decompressed buffer."
  [data]
  (assert (>= (length data) 24) "xz data too short")

  # --- Stream Header ---
  (assert (and (= (get data 0) 0xFD) (= (get data 1) 0x37)
               (= (get data 2) 0x7A) (= (get data 3) 0x58)
               (= (get data 4) 0x5A) (= (get data 5) 0x00))
          "not an xz file (bad magic)")

  (def stream-flags (buffer/slice data 6 8))
  (def hdr-crc (read-u32le data 8))
  (assert (= hdr-crc (int/to-number (crc32/crc32 stream-flags)))
          "xz stream header CRC32 mismatch")

  (def check-type (get data 7))
  (var pos 12)

  # --- Footer ---
  (def footer-start (- (length data) 12))
  (assert (and (= (get data (- (length data) 2)) 0x59)
               (= (get data (- (length data) 1)) 0x5A))
          "xz footer magic mismatch")

  # --- Block Header ---
  (def size-byte (get data pos))
  (assert (not= size-byte 0) "expected block header, got index indicator")
  (def block-hdr-size (* (+ size-byte 1) 4))

  # Verify block header CRC32
  (def block-hdr-data (buffer/slice data pos (+ pos (- block-hdr-size 4))))
  (def block-hdr-crc (read-u32le data (+ pos (- block-hdr-size 4))))
  (assert (= block-hdr-crc (int/to-number (crc32/crc32 block-hdr-data)))
          "xz block header CRC32 mismatch")
  (+= pos block-hdr-size)

  # --- Find LZMA2 data length from index ---
  (def backward-size (+ (* (read-u32le data (+ footer-start 4)) 4) 4))
  (def index-start (- footer-start backward-size))
  (assert (>= index-start 0) "xz backward-size exceeds stream length")

  (var ipos (+ index-start 1))  # skip index indicator
  (def [num-records ipos2] (read-multibyte data ipos))
  (set ipos ipos2)
  (def [unpadded-size ipos3] (read-multibyte data ipos))
  (set ipos ipos3)
  (def [uncomp-size _] (read-multibyte data ipos))

  (def check-size (case check-type
                    0x00 0  0x04 8
                    (error (string "unsupported check type: " check-type))))
  (def lzma2-len (- unpadded-size block-hdr-size check-size))

  # Decompress LZMA2
  (def decompressed (lzma2-decode data pos lzma2-len))

  # Verify CRC64
  (when (= check-type 0x04)
    # Block padding aligns (block_header + compressed_data) to 4 bytes
    (def block-start 12)  # stream header is 12 bytes
    (def data-end (+ pos lzma2-len))
    (var check-start data-end)
    (while (not= (% (- check-start block-start) 4) 0)
      (++ check-start))
    (var expected-crc (int/u64 0))
    (for i 0 8
      (def b (int/u64 (get data (+ check-start i))))
      (set expected-crc (bor expected-crc (blshift b (* i 8)))))
    (assert (= (crc64/crc64 decompressed) expected-crc) "xz CRC64 check mismatch"))

  (assert (= (length decompressed) uncomp-size)
          (string "xz size mismatch: expected " uncomp-size " got " (length decompressed)))

  decompressed)
