# DEFLATE Compression (RFC 1951)
#
# DEFLATE combines LZ77 and Huffman coding into a single algorithm:
#   1. LZ77 replaces repeated byte sequences with (distance, length) pairs
#   2. Huffman coding assigns short bit codes to frequent symbols
#
# The output is a sequence of blocks, each either:
#   Type 0: stored (uncompressed)
#   Type 1: compressed with fixed (predefined) Huffman tables
#   Type 2: compressed with dynamic (per-block) Huffman tables
#
# The literal/length alphabet has 286 symbols:
#   0-255: literal bytes
#   256: end of block
#   257-285: length codes (with extra bits for the actual length)
#
# The distance alphabet has 30 symbols (with extra bits).

(import ./bitio)
(import ./huffman)
(import ./lz)

# --- Length and distance encoding tables (RFC 1951, section 3.2.5) ---

# Length codes: symbol 257-285 encode lengths 3-258
# Each entry: [base-length extra-bits]
(def length-table
  @[[3 0] [4 0] [5 0] [6 0] [7 0] [8 0] [9 0] [10 0]
    [11 1] [13 1] [15 1] [17 1]
    [19 2] [23 2] [27 2] [31 2]
    [35 3] [43 3] [51 3] [59 3]
    [67 4] [83 4] [99 4] [115 4]
    [131 5] [163 5] [195 5] [227 5]
    [258 0]])

# Distance codes: symbol 0-29 encode distances 1-32768
# Each entry: [base-distance extra-bits]
(def distance-table
  @[[1 0] [2 0] [3 0] [4 0]
    [5 1] [7 1]
    [9 2] [13 2]
    [17 3] [25 3]
    [33 4] [49 4]
    [65 5] [97 5]
    [129 6] [193 6]
    [257 7] [385 7]
    [513 8] [769 8]
    [1025 9] [1537 9]
    [2049 10] [3073 10]
    [4097 11] [6145 11]
    [8193 12] [12289 12]
    [16385 13] [24577 13]])

(defn- find-length-code
  "Find the length code (257-285) for a given match length (3-258)."
  [len]
  (var code 0)
  (for i 0 (length length-table)
    (def [base extra] (get length-table i))
    (if (and (<= base len)
             (or (= i (- (length length-table) 1))
                 (> (get-in length-table [(+ i 1) 0]) len)))
      (do (set code i) (break))))
  code)

(defn- find-dist-code
  "Find the distance code (0-29) for a given distance (1-32768)."
  [dist]
  (var code 0)
  (for i 0 (length distance-table)
    (def [base extra] (get distance-table i))
    (if (and (<= base dist)
             (or (= i (- (length distance-table) 1))
                 (> (get-in distance-table [(+ i 1) 0]) dist)))
      (do (set code i) (break))))
  code)

# --- Decompression ---

(defn- read-huffman-symbol
  "Read one Huffman-coded symbol from the bit reader.
   DEFLATE stores codes MSB-first in an LSB bitstream.
   We read one bit at a time and walk the decode tree."
  [reader tree]
  (var node tree)
  (while (indexed? node)
    (def bit (bitio/read-bits reader 1))
    (set node (get node bit))
    (when (nil? node)
      (error "invalid Huffman code in DEFLATE stream")))
  node)

(defn- decode-dynamic-tables
  "Decode the dynamic Huffman tables from a type-2 DEFLATE block.
   Returns [litlen-tree dist-tree]."
  [reader]
  # Number of literal/length codes (257-286)
  (def hlit (+ (bitio/read-bits reader 5) 257))
  # Number of distance codes (1-32)
  (def hdist (+ (bitio/read-bits reader 5) 1))
  # Number of code length codes (4-19)
  (def hclen (+ (bitio/read-bits reader 4) 4))

  # Code length code lengths come in a permuted order
  (def cl-order @[16 17 18 0 8 7 9 6 10 5 11 4 12 3 13 2 14 1 15])
  (def cl-lengths (array/new-filled 19 0))
  (for i 0 hclen
    (put cl-lengths (get cl-order i) (bitio/read-bits reader 3)))

  # Build the code-length Huffman tree
  (def cl-tree (huffman/build-decode-table cl-lengths))

  # Decode the literal/length + distance code lengths
  (def total (+ hlit hdist))
  (def all-lengths @[])
  (while (< (length all-lengths) total)
    (def sym (read-huffman-symbol reader cl-tree))
    (cond
      (< sym 16)
      (array/push all-lengths sym)

      (= sym 16)
      (do
        # Repeat previous length 3-6 times
        (def repeat-count (+ (bitio/read-bits reader 2) 3))
        (def prev (get all-lengths (- (length all-lengths) 1)))
        (for _ 0 repeat-count
          (array/push all-lengths prev)))

      (= sym 17)
      (do
        # Repeat 0 for 3-10 times
        (def repeat-count (+ (bitio/read-bits reader 3) 3))
        (for _ 0 repeat-count
          (array/push all-lengths 0)))

      (= sym 18)
      (do
        # Repeat 0 for 11-138 times
        (def repeat-count (+ (bitio/read-bits reader 7) 11))
        (for _ 0 repeat-count
          (array/push all-lengths 0)))))

  # Split into literal/length and distance code lengths
  (def litlen-lengths (array/slice all-lengths 0 hlit))
  (def dist-lengths (array/slice all-lengths hlit))

  # Build decode trees
  [(huffman/build-decode-table litlen-lengths)
   (huffman/build-decode-table dist-lengths)])

(defn decompress
  "Decompress DEFLATE data from a byte buffer.
   Returns the decompressed buffer."
  [data]
  (def reader (bitio/make-reader data :lsb))
  (def output @"")
  (var done false)

  (while (not done)
    # Read block header
    (def bfinal (bitio/read-bits reader 1))
    (def btype (bitio/read-bits reader 2))

    (cond
      # Type 0: stored (uncompressed) block
      (= btype 0)
      (do
        (bitio/align-byte reader)
        (def len (bitio/read-bits reader 16))
        (def nlen (bitio/read-bits reader 16))
        # nlen should be the one's complement of len
        (for _ 0 len
          (buffer/push-byte output (bitio/read-bits reader 8))))

      # Type 1: fixed Huffman codes
      (= btype 1)
      (let [litlen-tree (huffman/build-decode-table (huffman/deflate-fixed-litlen-lengths))
            dist-tree (huffman/build-decode-table (huffman/deflate-fixed-dist-lengths))]
        (while true
          (def sym (read-huffman-symbol reader litlen-tree))
          (cond
            # Literal byte
            (< sym 256)
            (buffer/push-byte output sym)

            # End of block
            (= sym 256)
            (break)

            # Length/distance pair
            :else
            (let [len-idx (- sym 257)
                  [base-len extra-bits] (get length-table len-idx)
                  extra (if (> extra-bits 0) (bitio/read-bits reader extra-bits) 0)
                  match-len (+ base-len extra)
                  dist-sym (read-huffman-symbol reader dist-tree)
                  [base-dist dist-extra] (get distance-table dist-sym)
                  dist-bits (if (> dist-extra 0) (bitio/read-bits reader dist-extra) 0)
                  match-dist (+ base-dist dist-bits)]
              (assert (>= (- (length output) match-dist) 0)
                      "match distance exceeds available data")
              # Copy from output buffer (may overlap for dist < len)
              (for i 0 match-len
                (def src-pos (- (length output) match-dist))
                (buffer/push-byte output (get output src-pos)))))))

      # Type 2: dynamic Huffman codes
      (= btype 2)
      (let [[litlen-tree dist-tree] (decode-dynamic-tables reader)]
        (while true
          (def sym (read-huffman-symbol reader litlen-tree))
          (cond
            (< sym 256)
            (buffer/push-byte output sym)

            (= sym 256)
            (break)

            :else
            (let [len-idx (- sym 257)
                  [base-len extra-bits] (get length-table len-idx)
                  extra (if (> extra-bits 0) (bitio/read-bits reader extra-bits) 0)
                  match-len (+ base-len extra)
                  dist-sym (read-huffman-symbol reader dist-tree)
                  [base-dist dist-extra] (get distance-table dist-sym)
                  dist-bits (if (> dist-extra 0) (bitio/read-bits reader dist-extra) 0)
                  match-dist (+ base-dist dist-bits)]
              (assert (>= (- (length output) match-dist) 0)
                      "match distance exceeds available data")
              (for i 0 match-len
                (def src-pos (- (length output) match-dist))
                (buffer/push-byte output (get output src-pos)))))))

      # Invalid block type
      (error (string "invalid DEFLATE block type: " btype)))

    (when (= bfinal 1) (set done true)))

  output)

# --- Compression ---

(defn- encode-tokens
  "Encode LZ77 tokens to a bit writer using the given Huffman tables.
   ll-codes/ll-lens are for the literal/length alphabet.
   d-codes/d-lens are for the distance alphabet."
  [writer tokens ll-codes ll-lens d-codes d-lens]
  (each token tokens
    (case (token 0)
      :lit
      (huffman/encode-one writer (token 1) ll-codes ll-lens true)

      :match
      (let [dist (token 1)
            mlen (token 2)
            len-code (find-length-code mlen)
            len-sym (+ 257 len-code)
            [base-len extra-bits] (get length-table len-code)
            len-extra (- mlen base-len)
            dist-code (find-dist-code dist)
            [base-dist dist-ebits] (get distance-table dist-code)
            dist-extra (- dist base-dist)]
        (huffman/encode-one writer len-sym ll-codes ll-lens true)
        (when (> extra-bits 0)
          (bitio/write-bits writer len-extra extra-bits))
        (huffman/encode-one writer dist-code d-codes d-lens true)
        (when (> dist-ebits 0)
          (bitio/write-bits writer dist-extra dist-ebits)))))
  # End of block symbol (256)
  (huffman/encode-one writer 256 ll-codes ll-lens true))

(defn compress-fixed
  "Compress tokens into a DEFLATE block with fixed Huffman codes (type 1).
   Returns the compressed byte buffer."
  [tokens]
  (def writer (bitio/make-writer @"" :lsb))
  (bitio/write-bits writer 1 1)   # BFINAL
  (bitio/write-bits writer 1 2)   # BTYPE = 01 (fixed Huffman)

  (def litlen-canon (huffman/build-canonical-codes (huffman/deflate-fixed-litlen-lengths)))
  (def dist-canon (huffman/build-canonical-codes (huffman/deflate-fixed-dist-lengths)))

  (encode-tokens writer tokens
                 (litlen-canon :codes) (litlen-canon :lengths)
                 (dist-canon :codes) (dist-canon :lengths))

  (bitio/flush-writer writer))

# --- Dynamic Huffman compression (type 2 blocks) ---

(def- cl-order
  "Permuted order for code-length code lengths (RFC 1951 section 3.2.7)."
  @[16 17 18 0 8 7 9 6 10 5 11 4 12 3 13 2 14 1 15])

(defn- rle-encode-lengths
  "Run-length encode an array of code lengths using DEFLATE symbols 0-18.
   Returns an array of tuples: [symbol &opt extra-value]."
  [lengths]
  (def result @[])
  (def n (length lengths))
  (var i 0)
  (while (< i n)
    (def val (get lengths i))
    (if (= val 0)
      (do
        # Count consecutive zeros
        (var run 1)
        (while (and (< (+ i run) n) (= (get lengths (+ i run)) 0))
          (++ run))
        # Encode zero runs
        (var encoded 0)
        (while (> run 0)
          (cond
            (>= run 11)
            (let [count (min run 138)]
              (array/push result @[18 (- count 11)])
              (-= run count)
              (+= encoded count))

            (>= run 3)
            (let [count (min run 10)]
              (array/push result @[17 (- count 3)])
              (-= run count)
              (+= encoded count))

            :else
            (do
              (array/push result @[0])
              (-= run 1)
              (++ encoded))))
        (+= i encoded))
      (do
        # Non-zero value: emit it, then check for repeats
        (array/push result @[val])
        (var run 0)
        (while (and (< (+ i 1 run) n)
                    (= (get lengths (+ i 1 run)) val))
          (++ run))
        # Encode repeats with symbol 16
        (var advanced 0)
        (while (> run 0)
          (if (>= run 3)
            (let [count (min run 6)]
              (array/push result @[16 (- count 3)])
              (-= run count)
              (+= advanced count))
            (do
              # Fewer than 3 repeats: emit as literal values
              (array/push result @[val])
              (-= run 1)
              (++ advanced))))
        (+= i (+ 1 advanced)))))
  result)

(defn compress-dynamic
  "Compress tokens into a DEFLATE block with dynamic Huffman codes (type 2).
   Returns the compressed byte buffer."
  [tokens]
  # Step 1: Count frequencies for literal/length and distance alphabets
  (def ll-freqs (array/new-filled 286 0))
  (def d-freqs (array/new-filled 30 0))

  # Always count end-of-block
  (put ll-freqs 256 1)

  (each token tokens
    (case (token 0)
      :lit
      (put ll-freqs (token 1) (+ (get ll-freqs (token 1)) 1))

      :match
      (let [mlen (token 2)
            dist (token 1)
            len-code (find-length-code mlen)
            len-sym (+ 257 len-code)
            dist-code (find-dist-code dist)]
        (put ll-freqs len-sym (+ (get ll-freqs len-sym) 1))
        (put d-freqs dist-code (+ (get d-freqs dist-code) 1)))))

  # Step 2: Build Huffman codes from frequencies
  (def ll-lengths (huffman/build-from-freqs ll-freqs 15))
  (var d-lengths (huffman/build-from-freqs d-freqs 15))

  # DEFLATE requires at least 1 distance code even if none are used
  (var has-dist false)
  (each l d-lengths (when (> l 0) (set has-dist true)))
  (when (not has-dist)
    (put d-lengths 0 1))

  (def ll-canon (huffman/build-canonical-codes ll-lengths))
  (def d-canon (huffman/build-canonical-codes d-lengths))

  # Step 3: Determine HLIT and HDIST (trim trailing zeros but respect minimums)
  # HLIT: number of litlen codes - 257, range 0..29 (so 257..286 codes)
  (var hlit (length ll-lengths))
  (while (and (> hlit 257) (= (get ll-lengths (- hlit 1)) 0))
    (-- hlit))

  # HDIST: number of distance codes - 1, range 0..29 (so 1..30 codes)
  (var hdist (length d-lengths))
  (while (and (> hdist 1) (= (get d-lengths (- hdist 1)) 0))
    (-- hdist))

  # Step 4: RLE-encode the combined code lengths
  (def combined-lengths (array/concat @[]
                                       (array/slice ll-lengths 0 hlit)
                                       (array/slice d-lengths 0 hdist)))
  (def rle-symbols (rle-encode-lengths combined-lengths))

  # Step 5: Count frequencies for the code-length alphabet (0-18)
  (def cl-freqs (array/new-filled 19 0))
  (each entry rle-symbols
    (def sym (get entry 0))
    (put cl-freqs sym (+ (get cl-freqs sym) 1)))

  # Build code-length Huffman codes
  (def cl-lengths (huffman/build-from-freqs cl-freqs 7))
  (def cl-canon (huffman/build-canonical-codes cl-lengths))
  (def cl-codes (cl-canon :codes))
  (def cl-lens (cl-canon :lengths))

  # Step 6: Determine HCLEN (trim trailing zeros in permuted order)
  (var hclen 19)
  (while (and (> hclen 4)
              (= (get cl-lengths (get cl-order (- hclen 1))) 0))
    (-- hclen))

  # Step 7: Write the block
  (def writer (bitio/make-writer @"" :lsb))

  # Block header
  (bitio/write-bits writer 1 1)   # BFINAL
  (bitio/write-bits writer 2 2)   # BTYPE = 10 (dynamic Huffman)

  # HLIT, HDIST, HCLEN
  (bitio/write-bits writer (- hlit 257) 5)
  (bitio/write-bits writer (- hdist 1) 5)
  (bitio/write-bits writer (- hclen 4) 4)

  # Code-length code lengths (3 bits each, in permuted order)
  (for i 0 hclen
    (bitio/write-bits writer (get cl-lengths (get cl-order i)) 3))

  # Encoded code lengths for litlen + distance alphabets
  (each entry rle-symbols
    (def sym (get entry 0))
    (huffman/encode-one writer sym cl-codes cl-lens true)
    (cond
      (= sym 16)
      (bitio/write-bits writer (get entry 1) 2)

      (= sym 17)
      (bitio/write-bits writer (get entry 1) 3)

      (= sym 18)
      (bitio/write-bits writer (get entry 1) 7)))

  # Encode the actual data tokens
  (encode-tokens writer tokens
                 (ll-canon :codes) (ll-canon :lengths)
                 (d-canon :codes) (d-canon :lengths))

  (bitio/flush-writer writer))

(defn compress
  "Compress data using DEFLATE.
   Tries both fixed (type 1) and dynamic (type 2) Huffman codes,
   returning whichever produces smaller output."
  [data]
  (def tokens (lz/compress data))
  (def fixed-result (compress-fixed tokens))
  (def dynamic-result (compress-dynamic tokens))
  (if (<= (length fixed-result) (length dynamic-result))
    fixed-result
    dynamic-result))
