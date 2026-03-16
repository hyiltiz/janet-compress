(import ../marble/bzip2)

(print "--- bzip2 format tests ---")

# Basic round-trip
(let [data @"Hello World"
      compressed (bzip2/compress data)
      result (bzip2/decompress compressed)]
  (printf "  compressed: %d -> %d bytes" (length data) (length compressed))
  (assert (= (string result) (string data))
          (string "bzip2 round-trip failed: got '" result "'"))
  (print "  bzip2 round-trip (basic): OK"))

# Repeated data
(let [data (buffer/new-filled 500 (chr "A"))
      compressed (bzip2/compress data)
      result (bzip2/decompress compressed)]
  (printf "  compressed: %d -> %d bytes" (length data) (length compressed))
  (assert (= (string result) (string data))
          "bzip2 repeated data round-trip failed")
  (print "  bzip2 round-trip (repeated): OK"))

# Longer text
(let [data @"the quick brown fox jumps over the lazy dog, the quick brown fox"
      compressed (bzip2/compress data)
      result (bzip2/decompress compressed)]
  (assert (= (string result) (string data))
          "bzip2 longer text round-trip failed")
  (print "  bzip2 round-trip (longer text): OK"))

# Empty data
(let [data @""
      compressed (bzip2/compress data)
      result (bzip2/decompress compressed)]
  (assert (= (string result) "")
          "bzip2 empty round-trip failed")
  (print "  bzip2 round-trip (empty): OK"))

(print "--- all bzip2 tests passed ---")
