(import ../marble/codec)
(import ../marble/bitio)
(import ../marble/checksum/crc32)

# --- Codec tests ---

(print "--- codec tests ---")

(let [c (codec/identity-codec)]
  (:feed c @"hello")
  (:feed c @" world")
  (def out (:drain c))
  (assert (= (string out) "hello world")
          (string "identity codec: expected 'hello world', got '" out "'"))
  (print "  identity codec: OK"))

(let [c (codec/identity-codec)]
  (assert (nil? (:drain c))
          "empty drain should return nil")
  (print "  empty drain: OK"))

# --- Bit I/O tests ---

(print "--- bitio tests ---")

# LSB round-trip: write some bits, read them back
# Write 3 bits (5=101), 4 bits (12=1100), 1 bit (1)
# LSB packing: bits 0-2 = 101, bits 3-6 = 1100, bit 7 = 1
# byte = 1_1100_101 = 0xE5
(let [w (bitio/make-writer @"" :lsb)]
  (bitio/write-bits w 5 3)      # 101
  (bitio/write-bits w 12 4)     # 1100
  (bitio/write-bits w 1 1)      # 1
  (def buf (bitio/flush-writer w))
  (assert (= (length buf) 1) (string "expected 1 byte, got " (length buf)))
  (assert (= (get buf 0) 0xE5) (string "expected 0xE5, got " (get buf 0)))
  (print "  LSB write 8 bits: OK"))

(let [w (bitio/make-writer @"" :lsb)]
  (bitio/write-bits w 0xFF 8)
  (bitio/write-bits w 0x0A 8)
  (def buf (bitio/flush-writer w))
  (let [r (bitio/make-reader buf :lsb)]
    (assert (= (bitio/read-bits r 8) 0xFF) "LSB read byte 1")
    (assert (= (bitio/read-bits r 8) 0x0A) "LSB read byte 2"))
  (print "  LSB byte round-trip: OK"))

(let [w (bitio/make-writer @"" :lsb)]
  (bitio/write-bits w 5 3)
  (bitio/write-bits w 12 4)
  (bitio/write-bits w 1 1)
  (def buf (bitio/flush-writer w))
  (let [r (bitio/make-reader buf :lsb)]
    (assert (= (bitio/read-bits r 3) 5) "LSB read 3 bits")
    (assert (= (bitio/read-bits r 4) 12) "LSB read 4 bits")
    (assert (= (bitio/read-bits r 1) 1) "LSB read 1 bit"))
  (print "  LSB sub-byte round-trip: OK"))

# MSB round-trip
# Write 3 bits (5=101), 5 bits (25=11001)
# MSB packing: 101_11001 = 0xB9
(let [w (bitio/make-writer @"" :msb)]
  (bitio/write-bits w 5 3)      # 101
  (bitio/write-bits w 25 5)     # 11001
  (def buf (bitio/flush-writer w))
  (assert (= (length buf) 1) (string "MSB: expected 1 byte, got " (length buf)))
  (assert (= (get buf 0) 0xB9) (string "MSB: expected 0xB9, got " (get buf 0)))
  (print "  MSB write 8 bits: OK"))

(let [w (bitio/make-writer @"" :msb)]
  (bitio/write-bits w 5 3)      # 101
  (bitio/write-bits w 25 5)     # 11001
  (def buf (bitio/flush-writer w))
  (let [r (bitio/make-reader buf :msb)]
    (assert (= (bitio/read-bits r 3) 5) "MSB read 3 bits")
    (assert (= (bitio/read-bits r 5) 25) "MSB read 5 bits"))
  (print "  MSB sub-byte round-trip: OK"))

# Peek test
(let [r (bitio/make-reader @"\xAB" :lsb)]
  (def peeked (bitio/peek-bits r 4))
  (def read (bitio/read-bits r 4))
  (assert (= peeked read) "peek should match read")
  (print "  peek-bits: OK"))

# Multi-byte LSB round-trip with mixed sizes
(let [w (bitio/make-writer @"" :lsb)]
  (bitio/write-bits w 7 3)       # 111
  (bitio/write-bits w 0 5)       # 00000
  (bitio/write-bits w 255 8)     # 11111111
  (bitio/write-bits w 1 1)       # 1
  (def buf (bitio/flush-writer w))
  (let [r (bitio/make-reader buf :lsb)]
    (assert (= (bitio/read-bits r 3) 7) "multi-byte read 3")
    (assert (= (bitio/read-bits r 5) 0) "multi-byte read 5")
    (assert (= (bitio/read-bits r 8) 255) "multi-byte read 8")
    (assert (= (bitio/read-bits r 1) 1) "multi-byte read 1"))
  (print "  multi-byte LSB round-trip: OK"))

# --- CRC32 tests ---

(print "--- crc32 tests ---")

# Known test vector: CRC32("123456789") = 0xCBF43926
(let [result (crc32/crc32 @"123456789")
      expected (int/u64 0xCBF43926)]
  (assert (= result expected)
          (string "CRC32('123456789'): expected " expected ", got " result))
  (print "  CRC32('123456789') = 0xCBF43926: OK"))

# Incremental update should match one-shot
(let [state (crc32/init)
      state (crc32/update state @"1234")
      state (crc32/update state @"56789")
      result (crc32/finish state)]
  (assert (= result (int/u64 0xCBF43926))
          "incremental CRC32 should match one-shot")
  (print "  incremental CRC32: OK"))

# Empty buffer
(let [result (crc32/crc32 @"")]
  (assert (= result (int/u64 0x00000000))
          (string "CRC32('') expected 0, got " result))
  (print "  CRC32(''): OK"))

# Single byte test
(let [result (crc32/crc32 @"a")]
  (assert (= result (int/u64 0xE8B7BE43))
          (string "CRC32('a') expected 0xE8B7BE43, got " result))
  (print "  CRC32('a'): OK"))

(print "--- all phase 1 tests passed ---")
