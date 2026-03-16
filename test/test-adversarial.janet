# Adversarial and edge-case tests for marble compression library
#
# Tests boundary conditions, degenerate inputs, and stress cases
# that may expose bugs in the codec implementations.

(import ../marble/gzip)
(import ../marble/bzip2)
(import ../marble/xz)
(import ../marble/zstd)
(import ../marble/zip)
(import ../marble/png)
(import ../marble/deflate)
(import ../marble/bwt)
(import ../marble/mtf)
(import ../marble/rle)
(import ../marble/tar)
(import ../marble/pipeline)
(import ../marble/lzma)

# Helper: build a buffer of n copies of byte b
(defn- fill-buf [n b]
  (buffer/new-filled n b))

# Helper: verify round-trip for a codec
(defn- check-roundtrip [name compress-fn decompress-fn data]
  (def compressed (compress-fn data))
  (def result (decompress-fn compressed))
  (assert (= (string result) (string data))
          (string name " round-trip failed for " (length data) " bytes"))
  true)

(print "=== adversarial tests ===")

# ---------------------------------------------------------------
# 1. Empty input for all formats
# ---------------------------------------------------------------
(print "--- empty input ---")

(check-roundtrip "gzip-empty" gzip/compress gzip/decompress @"")
(print "  gzip empty: OK")

(check-roundtrip "bzip2-empty" bzip2/compress bzip2/decompress @"")
(print "  bzip2 empty: OK")

(check-roundtrip "xz-empty" xz/compress xz/decompress @"")
(print "  xz empty: OK")

(check-roundtrip "zstd-empty" zstd/compress zstd/decompress @"")
(print "  zstd empty: OK")

(let [archive (zip/create @[{:name "empty.txt" :data @""}])
      extracted (zip/extract archive)]
  (assert (= (length extracted) 1) "zip empty file count")
  (assert (= (length ((get extracted 0) :data)) 0) "zip empty file data")
  (print "  zip empty file: OK"))

(check-roundtrip "deflate-empty" deflate/compress deflate/decompress @"")
(print "  deflate empty: OK")

(check-roundtrip "lzma-empty" lzma/compress lzma/decompress @"")
(print "  lzma empty: OK")

# ---------------------------------------------------------------
# 2. Single-byte input
# ---------------------------------------------------------------
(print "--- single byte ---")

(check-roundtrip "gzip-1" gzip/compress gzip/decompress @"\x42")
(print "  gzip single byte: OK")

(check-roundtrip "bzip2-1" bzip2/compress bzip2/decompress @"\x00")
(print "  bzip2 single byte: OK")

(check-roundtrip "xz-1" xz/compress xz/decompress @"\xFF")
(print "  xz single byte: OK")

(check-roundtrip "zstd-1" zstd/compress zstd/decompress @"\x80")
(print "  zstd single byte: OK")

(check-roundtrip "deflate-1" deflate/compress deflate/decompress @"\x01")
(print "  deflate single byte: OK")

(check-roundtrip "lzma-1" lzma/compress lzma/decompress @"\xAB")
(print "  lzma single byte: OK")

# ---------------------------------------------------------------
# 3. Large repeated data (100KB+ of a single byte)
# ---------------------------------------------------------------
(print "--- large repeated data ---")

(def big-data (fill-buf 102400 0x41))

(check-roundtrip "gzip-100k" gzip/compress gzip/decompress big-data)
(print "  gzip 100KB repeated: OK")

(check-roundtrip "bzip2-100k" bzip2/compress bzip2/decompress big-data)
(print "  bzip2 100KB repeated: OK")

(check-roundtrip "xz-100k" xz/compress xz/decompress big-data)
(print "  xz 100KB repeated: OK")

(check-roundtrip "zstd-100k" zstd/compress zstd/decompress big-data)
(print "  zstd 100KB repeated: OK")

(check-roundtrip "deflate-100k" deflate/compress deflate/decompress big-data)
(print "  deflate 100KB repeated: OK")

# ---------------------------------------------------------------
# 4. All 256 byte values
# ---------------------------------------------------------------
(print "--- all 256 byte values ---")

(def all-bytes @"")
(for i 0 256 (buffer/push-byte all-bytes i))

(check-roundtrip "gzip-256" gzip/compress gzip/decompress all-bytes)
(print "  gzip all 256 bytes: OK")

(check-roundtrip "bzip2-256" bzip2/compress bzip2/decompress all-bytes)
(print "  bzip2 all 256 bytes: OK")

(check-roundtrip "xz-256" xz/compress xz/decompress all-bytes)
(print "  xz all 256 bytes: OK")

(check-roundtrip "zstd-256" zstd/compress zstd/decompress all-bytes)
(print "  zstd all 256 bytes: OK")

(check-roundtrip "deflate-256" deflate/compress deflate/decompress all-bytes)
(print "  deflate all 256 bytes: OK")

# ---------------------------------------------------------------
# 5. Binary data with no patterns (pseudo-random via modular arith)
# ---------------------------------------------------------------
(print "--- pseudo-random (incompressible) data ---")

(def prng-data @"")
(var prng-state 7)
(for _ 0 4096
  (set prng-state (% (+ (* prng-state 1103515245) 12345) 256))
  (buffer/push-byte prng-data prng-state))

(check-roundtrip "gzip-prng" gzip/compress gzip/decompress prng-data)
(print "  gzip pseudo-random 4KB: OK")

(check-roundtrip "bzip2-prng" bzip2/compress bzip2/decompress prng-data)
(print "  bzip2 pseudo-random 4KB: OK")

(check-roundtrip "xz-prng" xz/compress xz/decompress prng-data)
(print "  xz pseudo-random 4KB: OK")

(check-roundtrip "zstd-prng" zstd/compress zstd/decompress prng-data)
(print "  zstd pseudo-random 4KB: OK")

(check-roundtrip "deflate-prng" deflate/compress deflate/decompress prng-data)
(print "  deflate pseudo-random 4KB: OK")

# ---------------------------------------------------------------
# 6. Data alternating between compressible and incompressible
# ---------------------------------------------------------------
(print "--- alternating compressible/incompressible ---")

(def alternating @"")
(for block 0 8
  (if (= (% block 2) 0)
    # compressible: repeated bytes
    (for _ 0 512 (buffer/push-byte alternating 0x61))
    # incompressible: pseudo-random
    (do
      (var s (+ block 13))
      (for _ 0 512
        (set s (% (+ (* s 1103515245) 12345) 256))
        (buffer/push-byte alternating s)))))

(check-roundtrip "gzip-alt" gzip/compress gzip/decompress alternating)
(print "  gzip alternating: OK")

(check-roundtrip "deflate-alt" deflate/compress deflate/decompress alternating)
(print "  deflate alternating: OK")

(check-roundtrip "bzip2-alt" bzip2/compress bzip2/decompress alternating)
(print "  bzip2 alternating: OK")

# ---------------------------------------------------------------
# 7. Huffman stress: only 1 unique symbol
# ---------------------------------------------------------------
(print "--- huffman stress: 1 symbol ---")

(def one-sym (fill-buf 1000 0x42))
(check-roundtrip "gzip-1sym" gzip/compress gzip/decompress one-sym)
(print "  gzip 1 unique symbol: OK")

(check-roundtrip "bzip2-1sym" bzip2/compress bzip2/decompress one-sym)
(print "  bzip2 1 unique symbol: OK")

# ---------------------------------------------------------------
# 8. Huffman stress: exactly 2 symbols
# ---------------------------------------------------------------
(print "--- huffman stress: 2 symbols ---")

(def two-sym @"")
(for i 0 1000
  (buffer/push-byte two-sym (if (= (% i 2) 0) 0x00 0xFF)))

(check-roundtrip "gzip-2sym" gzip/compress gzip/decompress two-sym)
(print "  gzip 2 symbols: OK")

(check-roundtrip "bzip2-2sym" bzip2/compress bzip2/decompress two-sym)
(print "  bzip2 2 symbols: OK")

# ---------------------------------------------------------------
# 9. Huffman stress: all 256 symbols equal frequency
# ---------------------------------------------------------------
(print "--- huffman stress: 256 symbols equal frequency ---")

(def eq-freq @"")
(for round 0 4
  (for b 0 256
    (buffer/push-byte eq-freq b)))

(check-roundtrip "gzip-eqfreq" gzip/compress gzip/decompress eq-freq)
(print "  gzip 256 equal frequency: OK")

(check-roundtrip "bzip2-eqfreq" bzip2/compress bzip2/decompress eq-freq)
(print "  bzip2 256 equal frequency: OK")

# ---------------------------------------------------------------
# 10. BWT with palindromes
# ---------------------------------------------------------------
(print "--- BWT edge cases ---")

(let [palindrome @"abcbaabcbaabcba"
      result (bwt/forward palindrome)
      restored (bwt/inverse (result :data) (result :index))]
  (assert (= (string restored) (string palindrome))
          "BWT palindrome round-trip failed")
  (print "  BWT palindrome: OK"))

# BWT all-same-byte
(let [same (fill-buf 100 0x61)
      result (bwt/forward same)
      restored (bwt/inverse (result :data) (result :index))]
  (assert (= (string restored) (string same))
          "BWT all-same round-trip failed")
  (print "  BWT all-same byte: OK"))

# BWT two alternating bytes
(let [alt @""
      _ (for i 0 200
          (buffer/push-byte alt (if (= (% i 2) 0) 0x41 0x42)))
      result (bwt/forward alt)
      restored (bwt/inverse (result :data) (result :index))]
  (assert (= (string restored) (string alt))
          "BWT alternating round-trip failed")
  (print "  BWT two alternating bytes: OK"))

# ---------------------------------------------------------------
# 11. MTF edge cases
# ---------------------------------------------------------------
(print "--- MTF edge cases ---")

# MTF with custom init-list (only 3 symbols)
(let [init-list @[10 20 30]
      data @"\x0A\x14\x1E\x0A\x0A"  # byte values 10, 20, 30, 10, 10
      encoded (mtf/encode data init-list)
      decoded (mtf/decode encoded init-list)]
  (assert (= (string decoded) (string data))
          "MTF custom init-list round-trip failed")
  (print "  MTF custom init-list: OK"))

# MTF with full 256 symbol list
(let [data all-bytes
      encoded (mtf/encode data)
      decoded (mtf/decode encoded)]
  (assert (= (string decoded) (string data))
          "MTF full alphabet round-trip failed")
  (print "  MTF full 256 alphabet: OK"))

# ---------------------------------------------------------------
# 12. RLE1 edge cases
# ---------------------------------------------------------------
(print "--- RLE1 edge cases ---")

# Run of exactly 4 (minimum to trigger RLE1)
(let [data (fill-buf 4 0x42)
      encoded (rle/rle1-encode data)
      decoded (rle/rle1-decode encoded)]
  (assert (= (string decoded) (string data))
          "RLE1 exact-4 failed")
  (print "  RLE1 run of exactly 4: OK"))

# Run of exactly 259 (maximum: 4 + 255)
(let [data (fill-buf 259 0x42)
      encoded (rle/rle1-encode data)
      decoded (rle/rle1-decode encoded)]
  (assert (= (string decoded) (string data))
          "RLE1 exact-259 failed")
  (print "  RLE1 run of exactly 259: OK"))

# Run of 3 (should NOT trigger RLE encoding)
(let [data (fill-buf 3 0x42)
      encoded (rle/rle1-encode data)
      decoded (rle/rle1-decode encoded)]
  (assert (= (string decoded) (string data))
          "RLE1 run-of-3 failed")
  # Encoded should just be the 3 raw bytes
  (assert (= (length encoded) 3) "RLE1 run-of-3 should not encode")
  (print "  RLE1 run of 3 (no encoding): OK"))

# Run longer than 259 (should split into multiple encoded runs)
(let [data (fill-buf 520 0x42)
      encoded (rle/rle1-encode data)
      decoded (rle/rle1-decode encoded)]
  (assert (= (string decoded) (string data))
          "RLE1 long run failed")
  (print "  RLE1 run of 520 (split): OK"))

# ---------------------------------------------------------------
# 13. RLE2 edge cases
# ---------------------------------------------------------------
(print "--- RLE2 edge cases ---")

# Long zero run
(let [data @""
      _ (for _ 0 100 (buffer/push-byte data 0))
      encoded (rle/rle2-encode data)
      decoded (rle/rle2-decode encoded)]
  (assert (= (string decoded) (string data))
          "RLE2 long zero run failed")
  (print "  RLE2 100 zeros: OK"))

# No zeros at all
(let [data @""
      _ (for i 0 50 (buffer/push-byte data (+ i 1)))
      encoded (rle/rle2-encode data)
      decoded (rle/rle2-decode encoded)]
  (assert (= (string decoded) (string data))
          "RLE2 no zeros failed")
  (print "  RLE2 no zeros: OK"))

# Single zero
(let [data @"\x00"
      encoded (rle/rle2-encode data)
      decoded (rle/rle2-decode encoded)]
  (assert (= (string decoded) (string data))
          "RLE2 single zero failed")
  (print "  RLE2 single zero: OK"))

# Alternating zero and non-zero
(let [data @""
      _ (for i 0 50
          (buffer/push-byte data 0)
          (buffer/push-byte data (+ i 1)))
      encoded (rle/rle2-encode data)
      decoded (rle/rle2-decode encoded)]
  (assert (= (string decoded) (string data))
          "RLE2 alternating zero/nonzero failed")
  (print "  RLE2 alternating zero/nonzero: OK"))

# ---------------------------------------------------------------
# 14. Pipeline combinations: tar+gzip, tar+bzip2, tar+zstd
# ---------------------------------------------------------------
(print "--- pipeline combinations ---")

(def test-files @[{:name "a.txt" :data @"hello from file A"}
                  {:name "b.txt" :data @"hello from file B, slightly longer data here"}
                  {:name "c.bin" :data (fill-buf 500 0xFF)}])

# tar+gzip
(let [compressed (pipeline/compress [:tar :gzip] test-files)
      extracted (pipeline/decompress [:tar :gzip] compressed)]
  (assert (= (length extracted) 3) "tar+gzip file count")
  (assert (= (string ((get extracted 0) :data)) "hello from file A") "tar+gzip file A")
  (print "  tar+gzip pipeline: OK"))

# tar+bzip2
(let [compressed (pipeline/compress [:tar :bzip2] test-files)
      extracted (pipeline/decompress [:tar :bzip2] compressed)]
  (assert (= (length extracted) 3) "tar+bzip2 file count")
  (assert (= (string ((get extracted 0) :data)) "hello from file A") "tar+bzip2 file A")
  (print "  tar+bzip2 pipeline: OK"))

# tar+zstd
(let [compressed (pipeline/compress [:tar :zstd] test-files)
      extracted (pipeline/decompress [:tar :zstd] compressed)]
  (assert (= (length extracted) 3) "tar+zstd file count")
  (assert (= (string ((get extracted 0) :data)) "hello from file A") "tar+zstd file A")
  (print "  tar+zstd pipeline: OK"))

# tar+xz
(let [compressed (pipeline/compress [:tar :xz] test-files)
      extracted (pipeline/decompress [:tar :xz] compressed)]
  (assert (= (length extracted) 3) "tar+xz file count")
  (print "  tar+xz pipeline: OK"))

# ---------------------------------------------------------------
# 15. Round-trip on specific data sizes
# ---------------------------------------------------------------
(print "--- round-trip at boundary sizes ---")

(def boundary-sizes @[0 1 2 3 255 256 257 1023 1024 1025 65535 65536])

(each sz boundary-sizes
  (def data (buffer/new sz))
  (for i 0 sz
    (buffer/push-byte data (% (* i 37) 256)))

  (check-roundtrip (string "gzip-sz" sz) gzip/compress gzip/decompress data)
  (check-roundtrip (string "deflate-sz" sz) deflate/compress deflate/decompress data))
(print "  gzip+deflate boundary sizes (0..65536): OK")

(each sz @[0 1 2 3 255 256 257 1023 1024 1025]
  (def data (buffer/new sz))
  (for i 0 sz
    (buffer/push-byte data (% (* i 37) 256)))
  (check-roundtrip (string "bzip2-sz" sz) bzip2/compress bzip2/decompress data))
(print "  bzip2 boundary sizes (0..1025): OK")

(each sz @[0 1 2 3 255 256 257 1023 1024 1025]
  (def data (buffer/new sz))
  (for i 0 sz
    (buffer/push-byte data (% (* i 37) 256)))
  (check-roundtrip (string "xz-sz" sz) xz/compress xz/decompress data))
(print "  xz boundary sizes (0..1025): OK")

(each sz @[0 1 2 3 255 256 257 1023 1024 1025]
  (def data (buffer/new sz))
  (for i 0 sz
    (buffer/push-byte data (% (* i 37) 256)))
  (check-roundtrip (string "zstd-sz" sz) zstd/compress zstd/decompress data))
(print "  zstd boundary sizes (0..1025): OK")

# ---------------------------------------------------------------
# 16. PNG edge cases
# ---------------------------------------------------------------
(print "--- PNG edge cases ---")

# 1x1 grayscale
(let [img {:width 1 :height 1 :channels 1 :data @"\x00"}
      encoded (png/encode img)
      decoded (png/decode encoded)]
  (assert (= (get (decoded :data) 0) 0) "PNG 1x1 black")
  (print "  PNG 1x1 grayscale: OK"))

# All-white large image
(let [w 64 h 64 ch 1
      data (fill-buf (* w h ch) 0xFF)
      encoded (png/encode {:width w :height h :channels ch :data data})
      decoded (png/decode encoded)]
  (assert (= (string (decoded :data)) (string data)) "PNG all-white round-trip")
  (print "  PNG 64x64 all-white: OK"))

# ---------------------------------------------------------------
# 17. Tar with empty file and zero-length data
# ---------------------------------------------------------------
(print "--- tar edge cases ---")

(let [entries @[{:name "empty.txt" :data @""}
                {:name "nonempty.txt" :data @"abc"}]
      archive (tar/create entries)
      extracted (tar/extract archive)]
  (assert (= (length extracted) 2) "tar 2 files")
  (assert (= (length ((get extracted 0) :data)) 0) "tar empty file size")
  (assert (= (string ((get extracted 1) :data)) "abc") "tar nonempty file data")
  (print "  tar with empty file: OK"))

# Tar with single file
(let [entries @[{:name "solo.txt" :data @"solo content"}]
      archive (tar/create entries)
      extracted (tar/extract archive)]
  (assert (= (length extracted) 1) "tar single file count")
  (print "  tar single file: OK"))

# ---------------------------------------------------------------
# 18. LZMA with various sizes
# ---------------------------------------------------------------
(print "--- LZMA edge cases ---")

(check-roundtrip "lzma-2" lzma/compress lzma/decompress @"\xAA\xBB")
(print "  LZMA 2 bytes: OK")

(check-roundtrip "lzma-repeated" lzma/compress lzma/decompress (fill-buf 5000 0x42))
(print "  LZMA 5KB repeated: OK")

(check-roundtrip "lzma-allbytes" lzma/compress lzma/decompress all-bytes)
(print "  LZMA all 256 bytes: OK")

(print "=== all adversarial tests passed ===")
