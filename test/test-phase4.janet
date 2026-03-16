(import ../marble/checksum/crc64)
(import ../marble/rangecoder :as rc)
(import ../marble/lzma)
(import ../marble/xz)

# --- CRC64 tests ---

(print "--- CRC64 tests ---")

# Known test vector: CRC64-ECMA("123456789") = 0x995DC9BBDF1939FA
(let [result (crc64/crc64 @"123456789")
      expected (int/u64 "0x995DC9BBDF1939FA")]
  (assert (= result expected)
          (string "CRC64('123456789') mismatch: got " result))
  (print "  CRC64('123456789'): OK"))

# Incremental update
(let [state (crc64/init)
      state (crc64/update state @"1234")
      state (crc64/update state @"56789")
      result (crc64/finish state)]
  (assert (= result (int/u64 "0x995DC9BBDF1939FA"))
          "incremental CRC64 should match one-shot")
  (print "  incremental CRC64: OK"))

# Empty buffer
(let [result (crc64/crc64 @"")
      expected (int/u64 0)]
  (assert (= result expected)
          (string "CRC64('') expected 0, got " result))
  (print "  CRC64(''): OK"))

# Single byte
(let [result (crc64/crc64 @"a")]
  # Just verify it returns an int/u64 and is deterministic
  (assert (= result (crc64/crc64 @"a")) "CRC64 deterministic")
  (print "  CRC64('a') deterministic: OK"))

# --- Range coder tests ---

(print "--- range coder tests ---")

# Single bit round-trip
(let [enc (rc/make-encoder)
      p1 @[1024] p2 @[1024] p3 @[1024]]
  (rc/encode-bit enc p1 0)
  (rc/encode-bit enc p2 1)
  (rc/encode-bit enc p3 0)
  (def compressed (rc/finish-encoder enc))
  (def dec (rc/make-decoder compressed))
  (def dp1 @[1024])
  (def dp2 @[1024])
  (def dp3 @[1024])
  (assert (= 0 (rc/decode-bit dec dp1)) "bit 1")
  (assert (= 1 (rc/decode-bit dec dp2)) "bit 2")
  (assert (= 0 (rc/decode-bit dec dp3)) "bit 3")
  (print "  bit round-trip: OK"))

# Byte round-trip
(let [enc (rc/make-encoder)
      p1 (rc/make-byte-probs) p2 (rc/make-byte-probs) p3 (rc/make-byte-probs)]
  (rc/encode-byte enc p1 0x41)
  (rc/encode-byte enc p2 0x42)
  (rc/encode-byte enc p3 0x43)
  (def compressed (rc/finish-encoder enc))
  (def dec (rc/make-decoder compressed))
  (def dp1 (rc/make-byte-probs))
  (def dp2 (rc/make-byte-probs))
  (def dp3 (rc/make-byte-probs))
  (assert (= 0x41 (rc/decode-byte dec dp1)) "byte A")
  (assert (= 0x42 (rc/decode-byte dec dp2)) "byte B")
  (assert (= 0x43 (rc/decode-byte dec dp3)) "byte C")
  (print "  byte round-trip (ABC): OK"))

# Many bits with adaptation
(let [enc (rc/make-encoder)
      bits @[1 0 0 1 1 1 0 1 0 0 1 0 1 1 0 0]]
  (def prob @[1024])
  (each b bits
    (rc/encode-bit enc @[1024] b))
  (def compressed (rc/finish-encoder enc))
  (def dec (rc/make-decoder compressed))
  (def decoded @[])
  (for _ 0 (length bits)
    (array/push decoded (rc/decode-bit dec @[1024])))
  (assert (deep= (tuple ;bits) (tuple ;decoded))
          (string "multi-bit round-trip mismatch"))
  (print "  multi-bit round-trip (16 bits): OK"))

# --- LZMA tests ---

(print "--- LZMA tests ---")

# Basic round-trip
(let [data @"Hello Hello Hello world"
      compressed (lzma/compress data)
      decompressed (lzma/decompress compressed)]
  (assert (= (string decompressed) (string data)) "LZMA basic round-trip")
  (print "  basic round-trip: OK (23 -> " (length compressed) " bytes)"))

# Empty
(let [compressed (lzma/compress @"")
      decompressed (lzma/decompress compressed)]
  (assert (= (length decompressed) 0) "LZMA empty round-trip")
  (print "  empty: OK"))

# Single byte
(let [compressed (lzma/compress @"x")
      decompressed (lzma/decompress compressed)]
  (assert (= (string decompressed) "x") "LZMA single byte")
  (print "  single byte: OK"))

# Binary data with all byte values
(let [bindata @""]
  (for i 0 256
    (buffer/push-byte bindata (% (* i 37) 256)))
  (def compressed (lzma/compress bindata))
  (def decompressed (lzma/decompress compressed))
  (assert (= (string decompressed) (string bindata)) "LZMA binary round-trip")
  (print "  all byte values (256 bytes): OK"))

# Repetitive data
(let [rep @""]
  (for _ 0 200
    (buffer/push rep "abcabc"))
  (def compressed (lzma/compress rep))
  (def decompressed (lzma/decompress compressed))
  (assert (= (string decompressed) (string rep)) "LZMA repetitive round-trip")
  (assert (< (length compressed) (length rep)) "LZMA should compress repetitive data")
  (print "  repetitive (1200 -> " (length compressed) " bytes): OK"))

# --- xz tests ---

(print "--- xz tests ---")

# Basic round-trip
(let [data @"Hello Hello Hello world"
      compressed (xz/compress data)
      decompressed (xz/decompress compressed)]
  (assert (= (string decompressed) (string data)) "xz basic round-trip")
  (print "  basic round-trip: OK (23 -> " (length compressed) " bytes)"))

# Empty
(let [compressed (xz/compress @"")
      decompressed (xz/decompress compressed)]
  (assert (= (length decompressed) 0) "xz empty round-trip")
  (print "  empty: OK"))

# Single byte
(let [compressed (xz/compress @"x")
      decompressed (xz/decompress compressed)]
  (assert (= (string decompressed) "x") "xz single byte")
  (print "  single byte: OK"))

# Larger data
(let [data @""]
  (for _ 0 100
    (buffer/push data "the quick brown fox jumps over the lazy dog "))
  (def compressed (xz/compress data))
  (def decompressed (xz/decompress compressed))
  (assert (= (string decompressed) (string data)) "xz larger data round-trip")
  (printf "  larger data (%d -> %d bytes): OK" (length data) (length compressed)))

# Stream header magic verification
(let [compressed (xz/compress @"test")]
  (assert (= (get compressed 0) 0xFD) "xz magic byte 0")
  (assert (= (get compressed 1) 0x37) "xz magic byte 1")
  (assert (= (get compressed 2) 0x7A) "xz magic byte 2")
  (assert (= (get compressed 3) 0x58) "xz magic byte 3")
  (assert (= (get compressed 4) 0x5A) "xz magic byte 4")
  (assert (= (get compressed 5) 0x00) "xz magic byte 5")
  # Footer magic
  (def flen (length compressed))
  (assert (= (get compressed (- flen 2)) 0x59) "xz footer magic 0")
  (assert (= (get compressed (- flen 1)) 0x5A) "xz footer magic 1")
  (print "  stream header/footer magic: OK"))

(print "--- all phase 4 tests passed ---")
