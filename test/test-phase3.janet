(import ../marble/rle)
(import ../marble/mtf)
(import ../marble/bwt)

(print "--- RLE1 tests ---")

# Basic RLE1 encode/decode
(let [data @"aaaaaabbc"
      encoded (rle/rle1-encode data)
      decoded (rle/rle1-decode encoded)]
  (assert (= (string decoded) (string data))
          (string "RLE1 round-trip failed: got '" decoded "'"))
  (print "  RLE1 round-trip (runs): OK"))

# No runs
(let [data @"abcdef"
      encoded (rle/rle1-encode data)
      decoded (rle/rle1-decode encoded)]
  (assert (= (string decoded) (string data))
          "RLE1 round-trip (no runs) failed")
  (print "  RLE1 round-trip (no runs): OK"))

# Exactly 4 identical bytes
(let [data @"aaaa"
      encoded (rle/rle1-encode data)]
  # Should be: a a a a 0x00 (4 copies + 0 extra)
  (assert (= (length encoded) 5) "RLE1 aaaa should be 5 bytes")
  (assert (= (get encoded 4) 0) "RLE1 aaaa extra count should be 0")
  (def decoded (rle/rle1-decode encoded))
  (assert (= (string decoded) "aaaa") "RLE1 aaaa round-trip failed")
  (print "  RLE1 exactly 4: OK"))

(print "--- RLE2 tests ---")

# Encode zeros
(let [data @"\x00\x00\x00"    # 3 zeros
      encoded (rle/rle2-encode data)
      decoded (rle/rle2-decode encoded)]
  (assert (= (string decoded) (string data))
          (string "RLE2 zeros round-trip: got " (length decoded) " bytes"))
  (print "  RLE2 round-trip (zeros): OK"))

# Mixed data
(let [data @"\x00\x00\x05\x00\x03"
      encoded (rle/rle2-encode data)
      decoded (rle/rle2-decode encoded)]
  (assert (= (string decoded) (string data))
          "RLE2 mixed round-trip failed")
  (print "  RLE2 round-trip (mixed): OK"))

(print "--- MTF tests ---")

# Basic MTF encode/decode
(let [data @"abracadabra"
      encoded (mtf/encode data)
      decoded (mtf/decode encoded)]
  (assert (= (string decoded) (string data))
          (string "MTF round-trip failed: got '" decoded "'"))
  (print "  MTF round-trip: OK"))

# Repeated bytes should produce zeros after first occurrence
(let [data @"aaaa"
      encoded (mtf/encode data)]
  # First 'a' = position 97, then 0, 0, 0
  (assert (= (get encoded 1) 0) "MTF: second 'a' should be 0")
  (assert (= (get encoded 2) 0) "MTF: third 'a' should be 0")
  (assert (= (get encoded 3) 0) "MTF: fourth 'a' should be 0")
  (print "  MTF repeated bytes produce zeros: OK"))

(print "--- BWT tests ---")

# Basic BWT forward/inverse
(let [data @"banana"
      result (bwt/forward data)
      restored (bwt/inverse (result :data) (result :index))]
  (assert (= (string restored) "banana")
          (string "BWT round-trip failed: got '" restored "'"))
  (print "  BWT round-trip (banana): OK"))

# BWT should group similar contexts
(let [data @"abracadabra"
      result (bwt/forward data)
      restored (bwt/inverse (result :data) (result :index))]
  (assert (= (string restored) "abracadabra")
          "BWT round-trip (abracadabra) failed")
  (print "  BWT round-trip (abracadabra): OK"))

# Empty
(let [result (bwt/forward @"")
      restored (bwt/inverse (result :data) (result :index))]
  (assert (= (string restored) "") "BWT empty round-trip failed")
  (print "  BWT round-trip (empty): OK"))

# Single byte
(let [result (bwt/forward @"x")
      restored (bwt/inverse (result :data) (result :index))]
  (assert (= (string restored) "x") "BWT single byte round-trip failed")
  (print "  BWT round-trip (single): OK"))

# Full bzip2 pipeline: RLE1 -> BWT -> MTF -> RLE2 -> reverse
(print "--- bzip2 pipeline test ---")

(let [original @"the quick brown fox jumps over the lazy dog, the quick brown fox"
      # Forward pipeline
      rle1-out (rle/rle1-encode original)
      bwt-result (bwt/forward rle1-out)
      mtf-out (mtf/encode (bwt-result :data))
      rle2-out (rle/rle2-encode mtf-out)
      # Reverse pipeline
      rle2-dec (rle/rle2-decode rle2-out)
      mtf-dec (mtf/decode rle2-dec)
      bwt-dec (bwt/inverse mtf-dec (bwt-result :index))
      rle1-dec (rle/rle1-decode bwt-dec)]
  (assert (= (string rle1-dec) (string original))
          (string "full pipeline round-trip failed: got '" rle1-dec "'"))
  (print "  full bzip2 pipeline round-trip: OK"))

(print "--- all phase 3 component tests passed ---")
