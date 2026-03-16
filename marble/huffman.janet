# Huffman Coding
#
# Huffman coding assigns variable-length bit codes to symbols such that
# more frequent symbols get shorter codes. This is a prefix-free code:
# no code is a prefix of another, so decoding is unambiguous.
#
# All formats in marble use canonical Huffman codes, where:
#   1. Shorter codes come before longer codes
#   2. Codes of the same length are assigned in symbol order
#
# This means only the code lengths need to be transmitted —
# the actual codes can be reconstructed from the lengths alone.
#
# DEFLATE and zstd use LSB-first bit packing.
# bzip2 uses MSB-first bit packing.
# The Huffman module is agnostic to bit order — it just produces
# (symbol, code, length) tuples. The caller uses the appropriate
# bitio mode for reading/writing.

(import ./bitio)

# --- Building Huffman trees from frequencies ---

(defn- heap-parent [i] (math/floor (/ (- i 1) 2)))
(defn- heap-left [i] (+ (* 2 i) 1))
(defn- heap-right [i] (+ (* 2 i) 2))

(defn- heap-push
  "Push an item onto a min-heap ordered by (item 0)."
  [heap item]
  (array/push heap item)
  (var i (- (length heap) 1))
  (while (> i 0)
    (def p (heap-parent i))
    (when (>= (get-in heap [p 0]) (get-in heap [i 0]))
      (def tmp (get heap i))
      (put heap i (get heap p))
      (put heap p tmp)
      (set i p)
      (break))
    (break)))

(defn- heap-sift-down
  "Restore heap property from index i downward."
  [heap i]
  (def n (length heap))
  (var pos i)
  (while true
    (var smallest pos)
    (def l (heap-left pos))
    (def r (heap-right pos))
    (when (and (< l n) (< (get-in heap [l 0]) (get-in heap [smallest 0])))
      (set smallest l))
    (when (and (< r n) (< (get-in heap [r 0]) (get-in heap [smallest 0])))
      (set smallest r))
    (if (= smallest pos)
      (break)
      (do
        (def tmp (get heap pos))
        (put heap pos (get heap smallest))
        (put heap smallest tmp)
        (set pos smallest)))))

(defn- heap-pop
  "Remove and return the minimum element from a min-heap."
  [heap]
  (assert (> (length heap) 0) "heap is empty")
  (def result (get heap 0))
  (def last-item (array/pop heap))
  (when (> (length heap) 0)
    (put heap 0 last-item)
    (heap-sift-down heap 0))
  result)

(defn- heap-push-proper
  "Push with proper sift-up (not the broken early-break version)."
  [heap item]
  (array/push heap item)
  (var i (- (length heap) 1))
  (while (> i 0)
    (def p (heap-parent i))
    (when (>= (get-in heap [p 0]) (get-in heap [i 0]))
      (def tmp (get heap i))
      (put heap i (get heap p))
      (put heap p tmp)
      (set i p))
    (when (< (get-in heap [p 0]) (get-in heap [i 0]))
      (break))))

(defn build-from-freqs
  "Build Huffman code lengths from symbol frequencies.
   freqs is an array where freqs[i] = frequency of symbol i.
   max-len limits code length (15 for DEFLATE, 20 for bzip2).
   Returns an array of code lengths (0 = symbol not present)."
  [freqs &opt max-len]
  (default max-len 15)
  (def n (length freqs))
  (def lengths (array/new-filled n 0))

  # Count non-zero symbols
  (var count 0)
  (for i 0 n (when (> (get freqs i) 0) (++ count)))

  # Edge cases
  (when (= count 0) (break lengths))
  (when (= count 1)
    (for i 0 n
      (when (> (get freqs i) 0)
        (put lengths i 1)))
    (break lengths))

  # Build a min-heap of (frequency, node) pairs.
  # Leaf nodes are just symbol indices.
  # Internal nodes are [left right] pairs.
  (def heap @[])
  (for i 0 n
    (when (> (get freqs i) 0)
      (heap-push-proper heap @[(get freqs i) i])))

  # Merge nodes until one root remains
  (while (> (length heap) 1)
    (def a (heap-pop heap))
    (def b (heap-pop heap))
    (heap-push-proper heap @[(+ (a 0) (b 0)) @[a b]]))

  # Walk the tree to extract code lengths
  (defn walk [node depth]
    (if (number? (node 1))
      # Leaf: assign depth as code length
      (put lengths (node 1) depth)
      # Internal: recurse into children
      (let [children (node 1)]
        (walk (children 0) (+ depth 1))
        (walk (children 1) (+ depth 1)))))

  (when (> (length heap) 0)
    (walk (get heap 0) 0))

  # If any code length exceeds max-len, redistribute.
  # The Kraft inequality requires: sum(2^(-l_i)) <= 1
  # Capping a long code to max-len makes it "shorter" (uses more space),
  # so we need to lengthen some other codes to compensate.
  (var needs-limit false)
  (each l lengths (when (> l max-len) (set needs-limit true)))
  (when needs-limit
    # Cap all overlength codes
    (for i 0 n
      (when (> (get lengths i) max-len)
        (put lengths i max-len)))

    # Check and fix the Kraft inequality iteratively.
    # Compute Kraft sum as integer: sum(2^(max-len - l_i)) should equal 2^max-len
    (var kraft-sum 0)
    (for i 0 n
      (when (> (get lengths i) 0)
        (+= kraft-sum (blshift 1 (- max-len (get lengths i))))))
    (def target (blshift 1 max-len))

    # If kraft-sum > target, we have too many short codes.
    # Lengthen the shortest codes (increase their length by 1) until balanced.
    (while (> kraft-sum target)
      # Find the symbol with the shortest code (smallest length > 0)
      (var min-len (+ max-len 1))
      (var min-sym -1)
      (for i 0 n
        (when (and (> (get lengths i) 0) (< (get lengths i) min-len))
          (set min-len (get lengths i))
          (set min-sym i)))
      (when (or (= min-sym -1) (>= min-len max-len)) (break))
      # Lengthening this symbol by 1 reduces its Kraft contribution by half
      (def old-contrib (blshift 1 (- max-len min-len)))
      (put lengths min-sym (+ min-len 1))
      (def new-contrib (blshift 1 (- max-len (+ min-len 1))))
      (-= kraft-sum (- old-contrib new-contrib))))

  lengths)

# --- Canonical code assignment ---

(defn build-canonical-codes
  "Given an array of code lengths, assign canonical Huffman codes.
   Returns {:codes array :lengths array} where codes[i] and lengths[i]
   give the bit pattern and length for symbol i.
   Symbols with length 0 are not coded."
  [code-lengths]
  (def n (length code-lengths))
  (def codes (array/new-filled n 0))

  # Find the maximum code length
  (var max-len 0)
  (each l code-lengths (when (> l max-len) (set max-len l)))
  (when (= max-len 0) (break {:codes codes :lengths code-lengths}))

  # Step 1: Count how many codes of each length
  (def bl-count (array/new-filled (+ max-len 1) 0))
  (each l code-lengths
    (when (> l 0)
      (put bl-count l (+ (get bl-count l) 1))))

  # Step 2: Compute the starting code for each length.
  # The first code of length L is:
  #   next-code[L] = (next-code[L-1] + bl-count[L-1]) << 1
  (def next-code (array/new-filled (+ max-len 1) 0))
  (var code 0)
  (for bits 1 (+ max-len 1)
    (set code (blshift (+ code (get bl-count (- bits 1))) 1))
    (put next-code bits code))

  # Step 3: Assign codes to symbols in order
  (for i 0 n
    (def l (get code-lengths i))
    (when (> l 0)
      (put codes i (get next-code l))
      (put next-code l (+ (get next-code l) 1))))

  {:codes codes :lengths code-lengths})

# --- Decoding ---

(defn build-decode-table
  "Build a simple decode table from code lengths.
   Returns a table mapping code-length pairs to symbols.
   For educational clarity, we use a tree-walk approach rather
   than a fast lookup table."
  [code-lengths]
  (def canon (build-canonical-codes code-lengths))
  (def codes (canon :codes))
  (def lens (canon :lengths))
  (def n (length lens))

  # Build a binary tree for decoding.
  # Each node is either a leaf (a symbol number) or
  # a 2-element array [left-child right-child] where
  # bit 0 goes left, bit 1 goes right.
  (def root @[nil nil])

  (for i 0 n
    (def l (get lens i))
    (when (> l 0)
      (def c (get codes i))
      (var node root)
      # Walk from the MSB of the code down to the leaf
      (for bit-idx 0 (- l 1)
        (def bit (band (brshift c (- l 1 bit-idx)) 1))
        (when (nil? (get node bit))
          (put node bit @[nil nil]))
        (set node (get node bit)))
      # Place symbol at the final bit position
      (def last-bit (band c 1))
      (put node last-bit i)))

  root)

(defn decode-one
  "Decode one symbol from a bit reader using a decode tree.
   Reads bits one at a time (MSB of code first) and walks the tree.
   For DEFLATE (LSB bitstream), the caller must handle the bit reversal —
   DEFLATE codes are stored with the MSB of each code in the first
   bit position of the stream, which is the LSB of the byte."
  [reader tree]
  (var node tree)
  (while (indexed? node)
    (def bit (bitio/read-bits reader 1))
    (set node (get node bit))
    (assert (not (nil? node)) "invalid Huffman code"))
  node)

# --- Encoding ---

(defn encode-one
  "Encode a single symbol using the canonical codes.
   Writes the code bits to a bit writer.
   For DEFLATE, codes are written MSB-first into an LSB bitstream,
   which means we need to reverse the bit order."
  [writer sym codes lengths &opt reverse-bits]
  (def code (get codes sym))
  (def len (get lengths sym))
  (assert (> len 0) (string "symbol " sym " has no code"))
  (if reverse-bits
    # DEFLATE: reverse the bits of the code before writing to LSB stream
    (do
      (var reversed 0)
      (var c code)
      (for _ 0 len
        (set reversed (bor (blshift reversed 1) (band c 1)))
        (set c (brshift c 1)))
      (bitio/write-bits writer reversed len))
    # Normal: write MSB-first
    (bitio/write-bits writer code len)))

# --- DEFLATE fixed Huffman tables ---
# These are predefined tables specified by RFC 1951.

(defn deflate-fixed-litlen-lengths
  "Code lengths for DEFLATE fixed literal/length codes (288 symbols).
   Literals 0-143: 8 bits, 144-255: 9 bits,
   256-279: 7 bits, 280-287: 8 bits."
  []
  (def lens (array/new-filled 288 0))
  (for i 0 144 (put lens i 8))
  (for i 144 256 (put lens i 9))
  (for i 256 280 (put lens i 7))
  (for i 280 288 (put lens i 8))
  lens)

(defn deflate-fixed-dist-lengths
  "Code lengths for DEFLATE fixed distance codes (32 symbols).
   All distances use 5-bit codes."
  []
  (array/new-filled 32 5))
