(import ../marble/deflate)
(import ../marble/gzip)

(print "--- dynamic Huffman tests ---")

# Round-trip: dynamic compression must decompress correctly
(let [original @"Hello, World! Hello, World! Hello, World!"
      compressed (deflate/compress original)
      decompressed (deflate/decompress compressed)]
  (assert (= (string decompressed) (string original))
          "DEFLATE round-trip with auto-selection failed")
  (print "  DEFLATE round-trip (auto-select): OK"))

# Directly test compress-dynamic via the public compress function
# Use text data where dynamic tables should win over fixed
(let [original (buffer "The quick brown fox jumps over the lazy dog. "
                       "The quick brown fox jumps over the lazy dog. "
                       "The quick brown fox jumps over the lazy dog. "
                       "The quick brown fox jumps over the lazy dog. "
                       "The quick brown fox jumps over the lazy dog. "
                       "The quick brown fox jumps over the lazy dog. "
                       "The quick brown fox jumps over the lazy dog. "
                       "The quick brown fox jumps over the lazy dog. ")]
  (def compressed (deflate/compress original))
  (def decompressed (deflate/decompress compressed))
  (assert (= (string decompressed) (string original))
          "DEFLATE round-trip (repeated text) failed")
  (print (string "  DEFLATE repeated text: "
                  (length original) " -> " (length compressed) " bytes: OK")))

# Longer realistic text to exercise dynamic tables
(def lorem @"Lorem ipsum dolor sit amet, consectetur adipiscing elit. Sed do eiusmod tempor incididunt ut labore et dolore magna aliqua. Ut enim ad minim veniam, quis nostrud exercitation ullamco laboris nisi ut aliquip ex ea commodo consequat. Duis aute irure dolor in reprehenderit in voluptate velit esse cillum dolore eu fugiat nulla pariatur. Excepteur sint occaecat cupidatat non proident, sunt in culpa qui officia deserunt mollit anim id est laborum. Lorem ipsum dolor sit amet, consectetur adipiscing elit. Sed do eiusmod tempor incididunt ut labore et dolore magna aliqua. Ut enim ad minim veniam, quis nostrud exercitation ullamco laboris nisi ut aliquip ex ea commodo consequat.")

(let [compressed (deflate/compress lorem)
      decompressed (deflate/decompress compressed)]
  (assert (= (string decompressed) (string lorem))
          "DEFLATE round-trip (lorem) failed")
  (print (string "  DEFLATE lorem: "
                  (length lorem) " -> " (length compressed) " bytes: OK")))

# Verify through gzip as well (gzip calls deflate/compress)
(let [compressed (gzip/compress lorem)
      decompressed (gzip/decompress compressed)]
  (assert (= (string decompressed) (string lorem))
          "gzip round-trip with dynamic Huffman failed")
  (print (string "  gzip lorem: "
                  (length lorem) " -> " (length compressed) " bytes: OK")))

# Empty data still works
(let [original @""
      compressed (deflate/compress original)
      decompressed (deflate/decompress compressed)]
  (assert (= (string decompressed) "")
          "DEFLATE empty round-trip failed")
  (print "  DEFLATE empty: OK"))

# Single byte
(let [original @"X"
      compressed (deflate/compress original)
      decompressed (deflate/decompress compressed)]
  (assert (= (string decompressed) "X")
          "DEFLATE single byte round-trip failed")
  (print "  DEFLATE single byte: OK"))

# All same byte (should compress well, dynamic likely wins)
(let [original (buffer/new-filled 500 (chr "A"))
      compressed (deflate/compress original)
      decompressed (deflate/decompress compressed)]
  (assert (= (string decompressed) (string original))
          "DEFLATE all-same round-trip failed")
  (assert (< (length compressed) (length original))
          "DEFLATE should compress repeated data")
  (print (string "  DEFLATE all-same: 500 -> " (length compressed) " bytes: OK")))

# Binary data with limited alphabet (dynamic should help)
(def binary-data @"")
(for i 0 200
  (buffer/push-byte binary-data (% i 5)))
(let [compressed (deflate/compress binary-data)
      decompressed (deflate/decompress compressed)]
  (assert (= (string decompressed) (string binary-data))
          "DEFLATE binary round-trip failed")
  (print (string "  DEFLATE binary (5-symbol): "
                  (length binary-data) " -> " (length compressed) " bytes: OK")))

(print "--- all dynamic Huffman tests passed ---")
