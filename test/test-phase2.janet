(import ../marble/huffman)
(import ../marble/bitio)
(import ../marble/lz)
(import ../marble/deflate)
(import ../marble/gzip)

(print "--- huffman tests ---")

# Build codes from frequencies
(let [freqs @[0 0 0 0 5 0 0 0 0 0 3 0 0 0 0 0 2 0 0 0 1]
      lengths (huffman/build-from-freqs freqs)
      canon (huffman/build-canonical-codes lengths)]
  # Symbol 4 (freq 5) should have shortest code
  # Symbol 20 (freq 1) should have longest code
  (assert (> (get lengths 20) 0) "symbol 20 should have a code")
  (assert (<= (get lengths 4) (get lengths 20))
          "higher freq symbol should have shorter or equal code")
  (print "  build-from-freqs: OK"))

# DEFLATE fixed tables should produce valid trees
(let [litlen-tree (huffman/build-decode-table (huffman/deflate-fixed-litlen-lengths))
      dist-tree (huffman/build-decode-table (huffman/deflate-fixed-dist-lengths))]
  (assert (indexed? litlen-tree) "litlen tree should be an array/tuple")
  (assert (indexed? dist-tree) "dist tree should be an array/tuple")
  (print "  fixed tables build: OK"))

# Encode then decode round-trip
(let [freqs @[10 5 3 1]
      lengths (huffman/build-from-freqs freqs)
      canon (huffman/build-canonical-codes lengths)
      tree (huffman/build-decode-table lengths)
      codes (canon :codes)
      lens (canon :lengths)]
  # Encode symbols 0,1,2,3 then decode them
  (def w (bitio/make-writer @"" :msb))
  (each sym [0 1 2 3 0 0]
    (huffman/encode-one w sym codes lens))
  (def buf (bitio/flush-writer w))
  (def r (bitio/make-reader buf :msb))
  (def decoded @[])
  (for _ 0 6
    (array/push decoded (huffman/decode-one r tree)))
  (assert (deep= decoded @[0 1 2 3 0 0])
          (string "huffman round-trip: expected [0 1 2 3 0 0], got " (string/format "%j" decoded)))
  (print "  huffman encode/decode round-trip: OK"))

(print "--- lz77 tests ---")

# Repeated data should produce matches
(let [data @"abcabcabcabc"
      tokens (lz/compress data)]
  # Should have some :match tokens for the repetitions
  (var has-match false)
  (each t tokens
    (when (= (t 0) :match) (set has-match true)))
  (assert has-match "repeated data should produce LZ77 matches")
  (print "  LZ77 finds matches: OK"))

# Verify LZ77 output reconstructs correctly
(let [data @"abcabcabcabc"
      tokens (lz/compress data)
      output @""]
  (each t tokens
    (case (t 0)
      :lit (buffer/push-byte output (t 1))
      :match (let [dist (t 1) len (t 2)]
               (for i 0 len
                 (def src (- (length output) dist))
                 (buffer/push-byte output (get output src))))))
  (assert (= (string output) (string data))
          (string "LZ77 reconstruction: expected '" data "' got '" output "'"))
  (print "  LZ77 reconstruction: OK"))

# Non-repeating data should produce mostly literals
(let [tokens (lz/compress @"abcdefgh")]
  (var all-lit true)
  (each t tokens (when (= (t 0) :match) (set all-lit false)))
  (assert all-lit "non-repeating data should be all literals")
  (print "  LZ77 literals only: OK"))

(print "--- deflate tests ---")

# Round-trip: compress then decompress
(let [original @"Hello, World! Hello, World! Hello, World!"
      compressed (deflate/compress original)
      decompressed (deflate/decompress compressed)]
  (assert (= (string decompressed) (string original))
          (string "DEFLATE round-trip failed: got '" decompressed "'"))
  (print "  DEFLATE round-trip (repeated): OK"))

(let [original @"abcdefghijklmnop"
      compressed (deflate/compress original)
      decompressed (deflate/decompress compressed)]
  (assert (= (string decompressed) (string original))
          "DEFLATE round-trip (unique) failed")
  (print "  DEFLATE round-trip (unique): OK"))

# Empty data
(let [original @""
      compressed (deflate/compress original)
      decompressed (deflate/decompress compressed)]
  (assert (= (string decompressed) "")
          "DEFLATE empty round-trip failed")
  (print "  DEFLATE round-trip (empty): OK"))

(print "--- gzip tests ---")

# gzip round-trip
(let [original @"The quick brown fox jumps over the lazy dog"
      compressed (gzip/compress original)
      decompressed (gzip/decompress compressed)]
  (assert (= (string decompressed) (string original))
          "gzip round-trip failed")
  # Verify magic bytes
  (assert (= (get compressed 0) 0x1F) "gzip magic byte 1")
  (assert (= (get compressed 1) 0x8B) "gzip magic byte 2")
  (print "  gzip round-trip: OK"))

# gzip with repeated data (better compression)
(let [original (buffer/new-filled 1000 (chr "A"))
      compressed (gzip/compress original)
      decompressed (gzip/decompress compressed)]
  (assert (= (string decompressed) (string original))
          "gzip repeated data round-trip failed")
  (assert (< (length compressed) (length original))
          "gzip should compress repeated data")
  (print (string "  gzip compression: " (length original) " -> " (length compressed) " bytes: OK")))

(print "--- all phase 2 tests passed ---")
