# gzip format (RFC 1952)
#
# gzip wraps DEFLATE-compressed data with a simple header and trailer:
#
#   Header (10 bytes minimum):
#     1f 8b  — magic number
#     08     — compression method (8 = deflate)
#     flags  — FLG byte (FTEXT, FHCRC, FEXTRA, FNAME, FCOMMENT)
#     mtime  — 4 bytes, modification time (unix timestamp)
#     xfl    — extra flags (2 = max compression, 4 = fastest)
#     os     — operating system (0xFF = unknown)
#
#   Compressed data (DEFLATE)
#
#   Trailer (8 bytes):
#     CRC32  — of the uncompressed data
#     ISIZE  — size of uncompressed data mod 2^32

(import ./deflate)
(import ./checksum/crc32)

(defn- write-u32le
  "Write a 32-bit value as 4 little-endian bytes to buf.
   Uses arithmetic instead of bitwise ops to avoid 32-bit overflow."
  [buf val]
  (def v (math/floor val))
  (buffer/push-byte buf (% v 256))
  (buffer/push-byte buf (% (math/floor (/ v 256)) 256))
  (buffer/push-byte buf (% (math/floor (/ v 65536)) 256))
  (buffer/push-byte buf (% (math/floor (/ v 16777216)) 256)))

(defn- read-u32le
  "Read a 32-bit little-endian value from buf at offset pos."
  [buf pos]
  (+ (get buf pos)
     (* (get buf (+ pos 1)) 256)
     (* (get buf (+ pos 2)) 65536)
     (* (get buf (+ pos 3)) 16777216)))

(defn compress
  "Compress data in gzip format. Returns a buffer."
  [data &opt opts]
  (def out @"")

  # Header
  (buffer/push-byte out 0x1F)    # magic 1
  (buffer/push-byte out 0x8B)    # magic 2
  (buffer/push-byte out 0x08)    # method = deflate
  (buffer/push-byte out 0x00)    # flags = none
  # mtime = 0 (not set)
  (buffer/push-byte out 0x00)
  (buffer/push-byte out 0x00)
  (buffer/push-byte out 0x00)
  (buffer/push-byte out 0x00)
  (buffer/push-byte out 0x00)    # xfl
  (buffer/push-byte out 0xFF)    # os = unknown

  # Compressed data
  (def compressed (deflate/compress data))
  (buffer/push out compressed)

  # Trailer: CRC32 (little-endian)
  (def crc (crc32/crc32 data))
  (write-u32le out (int/to-number crc))

  # Trailer: ISIZE (little-endian, mod 2^32)
  (write-u32le out (% (length data) 4294967296))

  out)

(defn decompress
  "Decompress gzip data. Returns the decompressed buffer."
  [data]
  (assert (>= (length data) 18) "gzip data too short")

  # Verify magic number
  (assert (and (= (get data 0) 0x1F) (= (get data 1) 0x8B))
          "not a gzip file (bad magic)")
  (assert (= (get data 2) 0x08) "unsupported compression method")

  (def flags (get data 3))
  (var pos 10)

  # Skip optional fields based on flags
  # FEXTRA (bit 2)
  (when (> (band flags 0x04) 0)
    (assert (< (+ pos 1) (length data)) "truncated gzip FEXTRA field")
    (def xlen (bor (get data pos) (blshift (get data (+ pos 1)) 8)))
    (+= pos (+ 2 xlen)))

  # FNAME (bit 3) — null-terminated string
  (when (> (band flags 0x08) 0)
    (while (and (< pos (length data)) (not= (get data pos) 0)) (++ pos))
    (assert (< pos (length data)) "truncated gzip FNAME field")
    (++ pos))

  # FCOMMENT (bit 4) — null-terminated string
  (when (> (band flags 0x10) 0)
    (while (and (< pos (length data)) (not= (get data pos) 0)) (++ pos))
    (assert (< pos (length data)) "truncated gzip FCOMMENT field")
    (++ pos))

  # FHCRC (bit 1) — 2-byte header CRC
  (when (> (band flags 0x02) 0)
    (+= pos 2))

  # Decompress the DEFLATE data (everything between header and last 8 bytes)
  (def compressed-data (buffer/slice data pos (- (length data) 8)))
  (def decompressed (deflate/decompress compressed-data))

  # Verify CRC32
  (def trailer-start (- (length data) 8))
  (def expected-crc (read-u32le data trailer-start))
  (def actual-crc (int/to-number (crc32/crc32 decompressed)))
  (assert (= actual-crc expected-crc)
          (string "CRC32 mismatch: expected " expected-crc " got " actual-crc))

  # Verify size
  (def expected-size (read-u32le data (+ trailer-start 4)))
  (assert (= (% (length decompressed) 4294967296) expected-size)
          "size mismatch in gzip trailer")

  decompressed)
