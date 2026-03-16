(import ../marble/checksum/xxhash)
(import ../marble/fse)
(import ../marble/zstd)

# ---------------------------------------------------------------
# xxHash32 tests
# ---------------------------------------------------------------
(print "--- xxHash32 tests ---")

# Test vector: XXH32("", 0) = 0x02CC5D05
(let [h (xxhash/xxhash32 @"" 0)]
  (assert (= (int/to-number h) 0x02CC5D05)
          (string/format "XXH32(empty, 0): expected 0x02CC5D05, got 0x%08X"
                         (int/to-number h)))
  (print "  XXH32(empty, seed=0): OK"))

# Test vector: XXH32("", 2654435761) = 0x36B78AE7
(let [h (xxhash/xxhash32 @"" 2654435761)]
  (assert (= (int/to-number h) 0x36B78AE7)
          (string/format "XXH32(empty, prime): expected 0x36B78AE7, got 0x%08X"
                         (int/to-number h)))
  (print "  XXH32(empty, seed=prime): OK"))

# Test vector: XXH32("abc", 0) = 0x32D153FF
(let [h (xxhash/xxhash32 @"abc" 0)]
  (assert (= (int/to-number h) 0x32D153FF)
          (string/format "XXH32(abc, 0): expected 0x32D153FF, got 0x%08X"
                         (int/to-number h)))
  (print "  XXH32(abc, seed=0): OK"))

# Short input (< 16 bytes)
(let [data (buffer "Hello World")
      h (xxhash/xxhash32 data 0)]
  (printf "  XXH32(Hello World, 0) = 0x%08X" (int/to-number h))
  (print "  XXH32 short input: OK"))

# Longer input to exercise the 16-byte stripe path
(let [data (buffer "0123456789abcdef0123456789abcdef")
      h (xxhash/xxhash32 data 0)]
  (printf "  XXH32(32 bytes, 0) = 0x%08X" (int/to-number h))
  (print "  XXH32 stripe path: OK"))

# Determinism: same input always produces same hash
(let [data @"test data for hash"
      h1 (xxhash/xxhash32 data 42)
      h2 (xxhash/xxhash32 data 42)]
  (assert (= (int/to-number h1) (int/to-number h2))
          "XXH32 not deterministic")
  (print "  XXH32 determinism: OK"))

# Different seeds produce different hashes
(let [data @"same input"
      h1 (xxhash/xxhash32 data 0)
      h2 (xxhash/xxhash32 data 1)]
  (assert (not= (int/to-number h1) (int/to-number h2))
          "XXH32 same hash for different seeds")
  (print "  XXH32 different seeds: OK"))

# ---------------------------------------------------------------
# FSE encode/decode round-trip tests
# ---------------------------------------------------------------
(print "--- FSE tests ---")

# Skewed distribution
(let [freqs @[5 3 2 1]
      tbl (fse/make-fse-table freqs 4)
      symbols @[0 0 1 0 2 0 1 0 3]
      encoded (fse/fse-encode symbols tbl)
      decoded (fse/fse-decode encoded tbl)]
  (assert (deep= decoded symbols)
          (string "FSE skewed round-trip: expected " (describe symbols)
                  " got " (describe decoded)))
  (print "  FSE skewed distribution round-trip: OK"))

# Uniform distribution
(let [freqs @[4 4 4 4]
      tbl (fse/make-fse-table freqs 4)
      symbols @[0 1 2 3 0 1 2 3 3 2 1 0]
      encoded (fse/fse-encode symbols tbl)
      decoded (fse/fse-decode encoded tbl)]
  (assert (deep= decoded symbols)
          (string "FSE uniform round-trip failed"))
  (print "  FSE uniform distribution round-trip: OK"))

# Single symbol repeated
(let [freqs @[10 0 0]
      tbl (fse/make-fse-table freqs 4)
      symbols @[0 0 0 0 0]
      encoded (fse/fse-encode symbols tbl)
      decoded (fse/fse-decode encoded tbl)]
  (assert (deep= decoded symbols)
          "FSE single-symbol round-trip failed")
  (print "  FSE single symbol round-trip: OK"))

# Larger table log
(let [freqs @[10 5 3 2 1]
      tbl (fse/make-fse-table freqs 6)
      symbols @[0 1 0 2 0 0 3 0 1 0 4 0 0 1 0 2]
      encoded (fse/fse-encode symbols tbl)
      decoded (fse/fse-decode encoded tbl)]
  (assert (deep= decoded symbols)
          "FSE table-log=6 round-trip failed")
  (print "  FSE table-log=6 round-trip: OK"))

# Longer sequence
(let [freqs @[20 10 5]
      tbl (fse/make-fse-table freqs 5)
      symbols (do
                (def s @[])
                (for i 0 50
                  (array/push s (cond (< (% i 7) 3) 0
                                      (< (% i 7) 5) 1
                                      2)))
                s)
      encoded (fse/fse-encode symbols tbl)
      decoded (fse/fse-decode encoded tbl)]
  (assert (deep= decoded symbols) "FSE 50-symbol round-trip failed")
  (printf "  FSE 50-symbol: %d symbols -> %d bytes (%.1f bits/symbol)"
          (length symbols) (length encoded)
          (* 8.0 (/ (length encoded) (length symbols))))
  (print "  FSE long sequence round-trip: OK"))

# ---------------------------------------------------------------
# zstd compress/decompress round-trip tests
# ---------------------------------------------------------------
(print "--- zstd tests ---")

# Empty data
(let [data @""
      compressed (zstd/compress data)
      decompressed (zstd/decompress compressed)]
  (assert (= (length decompressed) 0) "zstd empty round-trip failed")
  (print "  zstd empty round-trip: OK"))

# Short string
(let [data (buffer "Hello World")
      compressed (zstd/compress data)
      decompressed (zstd/decompress compressed)]
  (assert (= (string decompressed) (string data))
          "zstd short round-trip failed")
  (printf "  zstd short: %d -> %d bytes" (length data) (length compressed))
  (print "  zstd short round-trip: OK"))

# Without checksum
(let [data (buffer "test without checksum")
      compressed (zstd/compress data {:checksum false})
      decompressed (zstd/decompress compressed)]
  (assert (= (string decompressed) (string data))
          "zstd no-checksum round-trip failed")
  (print "  zstd no-checksum round-trip: OK"))

# Binary data (all byte values)
(let [data (do (def b (buffer/new 256))
               (for i 0 256 (buffer/push-byte b i))
               b)
      compressed (zstd/compress data)
      decompressed (zstd/decompress compressed)]
  (assert (= (string decompressed) (string data))
          "zstd binary round-trip failed")
  (print "  zstd all-bytes round-trip: OK"))

# Larger data (1000 bytes)
(let [data (do (def b (buffer/new 1000))
               (for i 0 1000 (buffer/push-byte b (% i 256)))
               b)
      compressed (zstd/compress data)
      decompressed (zstd/decompress compressed)]
  (assert (= (string decompressed) (string data))
          "zstd 1000-byte round-trip failed")
  (printf "  zstd 1000 bytes: %d -> %d bytes" (length data) (length compressed))
  (print "  zstd 1000-byte round-trip: OK"))

# Verify magic bytes in compressed output
(let [compressed (zstd/compress @"test")]
  (assert (= (get compressed 0) 0x28) "magic byte 0 wrong")
  (assert (= (get compressed 1) 0xB5) "magic byte 1 wrong")
  (assert (= (get compressed 2) 0x2F) "magic byte 2 wrong")
  (assert (= (get compressed 3) 0xFD) "magic byte 3 wrong")
  (print "  zstd magic number: OK"))

# Verify checksum is included when requested
(let [data @"checksum test"
      with-cksum (zstd/compress data {:checksum true})
      without-cksum (zstd/compress data {:checksum false})]
  (assert (> (length with-cksum) (length without-cksum))
          "checksum version should be longer")
  (assert (= (- (length with-cksum) (length without-cksum)) 4)
          "checksum should add exactly 4 bytes")
  (print "  zstd checksum presence: OK"))

# Large data spanning FCS=2 (> 255 bytes, needs 2-byte frame content size)
(let [data (do (def b (buffer/new 300))
               (for i 0 300 (buffer/push-byte b (band i 0xFF)))
               b)
      compressed (zstd/compress data)
      decompressed (zstd/decompress compressed)]
  (assert (= (string decompressed) (string data))
          "zstd 300-byte round-trip failed")
  (print "  zstd 300-byte (2-byte FCS) round-trip: OK"))

(print "--- all phase 5 tests passed ---")
