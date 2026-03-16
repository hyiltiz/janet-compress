# Finite State Entropy (tANS)
#
# A table-based asymmetric numeral system (tANS) encoder/decoder.
# FSE is used by Zstandard for encoding match sequences (offsets, lengths)
# and for Huffman weight encoding.
#
# tANS is an entropy coder like Huffman but can achieve fractional-bit
# precision, approaching the Shannon entropy limit more closely.
#
# The key idea: a finite-state machine where each state transition
# encodes one symbol while emitting some bits to the output stream.
# The number of bits emitted depends on the current state and symbol,
# allowing fractional bit costs per symbol.
#
# This is a simplified educational implementation. Production zstd uses
# larger tables and more sophisticated normalization.

(import ./bitio)

# --- Table construction ---

(defn- normalize-freqs
  "Normalize frequency counts so they sum to table-size (a power of 2).
   Each non-zero frequency gets at least 1. Uses proportional scaling
   with a greedy correction pass to fix rounding errors."
  [freqs table-log]
  (def table-size (blshift 1 table-log))
  (def n (length freqs))
  (var total 0)
  (for i 0 n (+= total (get freqs i)))
  (when (= total 0) (break (array/new-filled n 0)))

  (def norm (array/new-filled n 0))

  # First pass: proportional scaling, minimum 1 for non-zero
  (var distributed 0)
  (for i 0 n
    (def f (get freqs i))
    (when (> f 0)
      (def scaled (max 1 (math/floor (/ (* f table-size) total))))
      (put norm i scaled)
      (+= distributed scaled)))

  # Correction pass: adjust to reach exact table-size
  (while (not= distributed table-size)
    (if (< distributed table-size)
      (do
        (var best -1)
        (var best-freq 0)
        (for i 0 n
          (when (and (> (get freqs i) best-freq) (> (get norm i) 0))
            (set best i)
            (set best-freq (get freqs i))))
        (when (>= best 0)
          (put norm best (+ (get norm best) 1))
          (++ distributed)))
      (do
        (var best -1)
        (var best-norm 1)
        (for i 0 n
          (when (> (get norm i) best-norm)
            (set best i)
            (set best-norm (get norm i))))
        (when (>= best 0)
          (put norm best (- (get norm best) 1))
          (-- distributed)))))

  norm)

(defn- spread-symbols
  "Spread symbols into a state table of given size.
   Uses the zstd spreading formula: step = (size >> 1) + (size >> 3) + 3
   This produces a well-distributed symbol placement."
  [norm-freqs table-log]
  (def table-size (blshift 1 table-log))
  (def step (+ (brshift table-size 1) (brshift table-size 3) 3))
  (def mask (- table-size 1))
  (def table (array/new-filled table-size -1))
  (var pos 0)

  (for sym 0 (length norm-freqs)
    (def count (get norm-freqs sym))
    (for _ 0 count
      (while (not= (get table (band pos mask)) -1)
        (set pos (+ pos 1)))
      (put table (band pos mask) sym)
      (set pos (+ pos step))))

  table)

(defn make-fse-table
  "Build FSE encode and decode tables from raw symbol frequencies.
   table-log controls table size (2^table-log states).

   Returns a table with :table-log, :norm-freqs, :symbol-spread,
   and :num-symbols fields needed by fse-encode and fse-decode."
  [freqs &opt table-log]
  (default table-log 6)
  (def norm (normalize-freqs freqs table-log))
  (def symbol-spread (spread-symbols norm table-log))

  {:table-log table-log
   :norm-freqs norm
   :symbol-spread symbol-spread
   :num-symbols (length norm)})

(defn- build-encoding-table
  "Build the encoding table from the spread and normalized frequencies.
   For each symbol with norm freq f, there are f cells in the spread table.
   During encoding, we track a 'sub-state' per symbol (which of the f cells
   we are currently pointing to), cycling through them."
  [spread norm table-log]
  (def table-size (blshift 1 table-log))

  # For each symbol, collect which positions it occupies in the spread table
  (def sym-positions @{})
  (for i 0 table-size
    (def sym (get spread i))
    (when (nil? (get sym-positions sym))
      (put sym-positions sym @[]))
    (array/push (get sym-positions sym) i))

  sym-positions)

(defn fse-encode
  "Encode a sequence of symbols using the FSE table.
   Returns a buffer of compressed bytes.

   The encoding uses a state machine. The state is always in [table-size, 2*table-size).
   For each symbol:
     1. Determine how many bits to output based on current state and symbol frequency
     2. Output those bits (low bits of state)
     3. Compute new state from the remaining bits and the symbol's spread position

   Encoding is done in reverse so that forward decoding reconstructs the original order."
  [symbols fse-tbl]
  (def table-log (fse-tbl :table-log))
  (def table-size (blshift 1 table-log))
  (def norm (fse-tbl :norm-freqs))
  (def spread (fse-tbl :symbol-spread))
  (def sym-positions (build-encoding-table spread norm table-log))

  # Per-symbol occurrence counter (cycles through the symbol's positions)
  (def sym-occ @{})
  (for sym 0 (length norm)
    (when (> (get norm sym) 0)
      (put sym-occ sym 0)))

  # Collect output bits during reverse pass
  (def bit-stack @[])

  # Initial state: table-size (the "lowest" valid state)
  (var state table-size)

  # Encode in reverse
  (def n (length symbols))
  (loop [idx :down-to [(- n 1) 0]]
    (def sym (get symbols idx))
    (def f (get norm sym))
    (assert (> f 0) (string "cannot encode symbol " sym " with zero frequency"))

    # How many bits to output:
    # We need state / (table-size / f) to fall in [0, f).
    # nb = ceil(log2(table-size / f)) on average, but exactly:
    # threshold = f * (2 ^ nb) where nb is chosen so state < threshold means nb bits,
    # otherwise nb+1 bits.

    # Compute the "rate" for this symbol
    # max-bits-out: the maximum number of bits to output
    (var nb-bits table-log)
    (var low-threshold f)
    # low-threshold = f: states in [table-size, table-size + f) need nb_bits bits
    # states in [table-size + f, 2*table-size) need nb_bits - 1 bits ... NO.
    # Let me use the standard tANS formula.

    # Standard tANS: for symbol with norm freq f,
    #   nb = table_log - floor(log2(f))
    #   nb_max = nb, nb_min = nb - 1 (if f is not a power of 2)
    #   threshold = f << (nb + 1)  ... wait, let's be precise.
    #
    # For a symbol with frequency f in a table of size R=2^table_log:
    #   k = table_log - floor(log2(f))
    #   if state >= f * 2^k  =>  output k bits
    #   else                 =>  output k-1 bits
    # After outputting bits: reduced_state = state >> bits_out
    # reduced_state is now in [f, 2f-1]

    (var k 0)
    (var fp f)
    (while (< fp table-size)
      (set fp (* fp 2))
      (++ k))
    # k = table_log - floor(log2(f))
    # threshold for k bits: f * 2^k = fp
    # But fp might equal table-size or 2*table-size

    (var bits-to-output 0)
    (if (>= state fp)
      (set bits-to-output k)
      (set bits-to-output (max 0 (- k 1))))

    # Output low bits
    (def mask (if (> bits-to-output 0) (- (blshift 1 bits-to-output) 1) 0))
    (def bits-out (band state mask))
    (array/push bit-stack [bits-out bits-to-output])

    # Reduced state
    (def reduced (if (> bits-to-output 0) (brshift state bits-to-output) state))
    # reduced should be in [f, 2f-1]

    # Map reduced state to a spread position
    (def positions (get sym-positions sym))
    (def pos-in-sym (- reduced f))
    (assert (and (>= pos-in-sym 0) (< pos-in-sym (length positions)))
            (string "pos-in-sym out of range: " pos-in-sym
                    " f=" f " reduced=" reduced " state=" state
                    " bits=" bits-to-output " k=" k " positions=" (length positions)))
    (def target-pos (get positions pos-in-sym))
    (set state (+ target-pos table-size)))

  # Write output
  (def writer (bitio/make-writer @"" :lsb))

  # Header: table-log (4 bits), final state (table-log bits), symbol count (16 bits)
  (bitio/write-bits writer table-log 4)
  (bitio/write-bits writer (- state table-size) table-log)
  (bitio/write-bits writer (band n 0xFF) 8)
  (bitio/write-bits writer (brshift n 8) 8)

  # Write bits in reverse order (unwinding the stack)
  (loop [i :down-to [(- (length bit-stack) 1) 0]]
    (def pair (get bit-stack i))
    (def val (get pair 0))
    (def nb (get pair 1))
    (when (> nb 0)
      (bitio/write-bits writer val nb)))

  (bitio/flush-writer writer))

(defn fse-decode
  "Decode an FSE-encoded buffer back to a sequence of symbols.
   Returns an array of symbol values."
  [buf fse-tbl]
  (def reader (bitio/make-reader buf :lsb))
  (def norm (fse-tbl :norm-freqs))
  (def spread (fse-tbl :symbol-spread))

  # Read header
  (def table-log (bitio/read-bits reader 4))
  (def table-size (blshift 1 table-log))
  (def init-state (bitio/read-bits reader table-log))
  (def count-lo (bitio/read-bits reader 8))
  (def count-hi (bitio/read-bits reader 8))
  (def num-symbols (+ count-lo (blshift count-hi 8)))

  # Build per-symbol position lists (same as encoder)
  (def sym-positions @{})
  (for i 0 table-size
    (def sym (get spread i))
    (when (nil? (get sym-positions sym))
      (put sym-positions sym @[]))
    (array/push (get sym-positions sym) i))

  # Decode: start from the initial state, read bits to advance
  (var state init-state)
  (def result @[])

  (for _ 0 num-symbols
    # Current state gives us the symbol
    (def sym (get spread state))
    (array/push result sym)

    (def f (get norm sym))

    # Compute k = table_log - floor(log2(f))
    (var k 0)
    (var fp f)
    (while (< fp table-size)
      (set fp (* fp 2))
      (++ k))

    # Find which position this state is for this symbol
    (def positions (get sym-positions sym))
    (var pos-idx -1)
    (for j 0 (length positions)
      (when (= (get positions j) state)
        (set pos-idx j)
        (break)))

    # The reduced state was (f + pos-idx)
    (def reduced (+ f pos-idx))

    # Determine how many bits were output: threshold check
    # if reduced * 2^k >= 2 * table-size => k bits were output (reduced < f*2 but >= some threshold)
    # Actually: during encoding, if state >= f*2^k, k bits; else k-1 bits
    # The encoder had state = reduced << bits + bits_out
    # So we reverse: read bits and reconstruct the encoder's state
    # But for decoding, we need to figure out nb from reduced.
    # Since reduced is in [f, 2f-1]:
    #   if reduced < 2*f - f = f... that's always true.
    # Actually the relationship:
    #   encoder state = reduced * 2^nb + bits_read
    #   and state was in [table-size, 2*table-size)
    #   reduced is in [f, 2f-1]
    # So:  table-size <= reduced * 2^nb + bits_read < 2*table-size
    # Since bits_read < 2^nb:
    #   table-size <= reduced * 2^nb + bits_read < reduced * 2^nb + 2^nb = (reduced+1) * 2^nb
    # We need table-size <= reduced * 2^nb, so nb >= log2(table-size / reduced)
    # And (reduced+1) * 2^nb <= 2*table-size + 1 or similar.
    #
    # Simpler: during encoding, nb = k if state >= f*2^k, else k-1.
    # The encoder's state before outputting was in [table-size, 2*table-size).
    # After outputting nb bits: reduced = state >> nb, in [f, 2f-1].
    # For nb = k:   reduced * 2^k is in [f*2^k, (2f-1)*2^k]
    #               state was in [reduced*2^k, reduced*2^k + 2^k - 1]
    #               which is a subset of [f*2^k, 2f*2^k - 1] = [table-size-ish, ...]
    # For nb = k-1: reduced * 2^(k-1) is in [f*2^(k-1), (2f-1)*2^(k-1)]
    #               state in [reduced*2^(k-1), reduced*2^(k-1)+2^(k-1)-1]
    #
    # The right approach: we know reduced is in [f, 2f-1].
    # The encoder chose nb = k when state >= f*2^k = fp.
    # When nb = k: state = reduced * 2^k + bits; range [reduced*2^k, (reduced+1)*2^k - 1]
    #              For this to be >= fp: reduced*2^k >= f*2^k, so reduced >= f. Always true.
    #              For this to be < 2*table-size: (reduced+1)*2^k <= 2*table-size
    #              i.e., reduced+1 <= 2*table-size/2^k = 2f (since 2^k * f = fp >= table-size)
    #              So reduced <= 2f-1. Always true.
    # When nb = k-1: state < fp = f*2^k.
    #              state = reduced*2^(k-1) + bits; max = (reduced+1)*2^(k-1)-1
    #              Need (reduced+1)*2^(k-1)-1 < f*2^k = f*2*2^(k-1)
    #              i.e., reduced+1 < 2f+1, so reduced <= 2f-1. Always true for max.
    #              Need state >= table-size: reduced*2^(k-1) >= table-size
    #              table-size <= f*2^k (by definition of k), so table-size/2^(k-1) <= 2f
    #              Need reduced >= table-size / 2^(k-1)
    #
    # So: if reduced * 2^(k-1) >= table-size, the encoder could have used k-1 bits.
    #     if reduced * 2^k < 2 * table-size, the encoder could have used k bits.
    # Both are generally true, so we need the same branching logic as the encoder.
    #
    # The encoder used: if state >= fp then k bits, else k-1 bits.
    # Since state = reduced << nb + bits:
    #   if nb = k:   state >= reduced * 2^k >= f * 2^k = fp. Checks out.
    #   if nb = k-1: state = reduced * 2^(k-1) + bits < (reduced+1) * 2^(k-1)
    #                Need this < fp = f * 2^k = 2f * 2^(k-1)
    #                So reduced+1 <= 2f, i.e. reduced < 2f. True since reduced <= 2f-1.
    # So the question is: what determines whether encoder used k or k-1?
    #
    # For decoding, we can determine nb as follows:
    #   if reduced * 2^(k-1) >= table-size then nb = k-1, else nb = k
    # Because with k-1 bits, the minimum state would be reduced*2^(k-1),
    # and that needs to be >= table-size. If not, then k bits must have been used.
    # Wait, that's not quite right either. Let me think again.
    #
    # The encoder had state in [table-size, 2*table-size).
    # It checked: if state >= fp, output k bits; else k-1 bits.
    # After outputting k bits:   new-reduced = state >> k, in [f, 2f-1]
    #   state was in [fp, 2*table-size) = [f*2^k, 2*table-size)
    #   reduced = state >> k, so reduced in [f, 2*table-size/2^k - 1]
    #   Since f*2^k >= table-size and f*2^k = fp, and 2^k = fp/f:
    #   2*table-size/2^k = 2*table-size*f/fp
    #   If fp = table-size exactly (f is a power of 2 dividing table-size):
    #     reduced in [f, 2f-1]
    #   If fp > table-size (f not power-of-2 aligned):
    #     reduced in [f, ...] but still at most 2f-1
    #
    # After outputting k-1 bits: reduced = state >> (k-1), in [f, 2f-1]
    #   state was in [table-size, fp) = [table-size, f*2^k)
    #   reduced = state >> (k-1), in [table-size/2^(k-1), f*2^k/2^(k-1)) = [..., 2f)
    #   So reduced in [table-size/2^(k-1), 2f-1]
    #   table-size/2^(k-1) = table-size * 2 / 2^k >= 2*table-size/fp = 2f (if fp = table-size)
    #   Hmm, that would mean reduced >= 2f which contradicts reduced <= 2f-1.
    #   Only works if fp > table-size.
    #   If fp = table-size: then [table-size, fp) is empty, k-1 bits never used. Makes sense:
    #     f is a perfect factor and k bits always.
    #   If fp > table-size: threshold = fp, encoder outputs k when state >= fp.
    #     After k-1 bits: reduced in [table-size/2^(k-1), 2f)
    #     After k bits: reduced in [fp/2^k, 2*table-size/2^k) = [f, ...]
    #
    # OK, the clean decoding formula:
    #   nb = k-1 if reduced * (1 << (k-1)) >= table-size else nb = k
    # Because if reduced is large enough that shifting by k-1 gives >= table-size,
    # then the encoder's state was >= table-size with just k-1 bits.
    # BUT we also need state < fp for the k-1 path.
    # reduced * 2^(k-1) < fp = f * 2^k = f * 2 * 2^(k-1) = 2f * 2^(k-1)
    # So reduced < 2f. True (reduced <= 2f-1).
    #
    # And state >= table-size: reduced * 2^(k-1) + bits >= table-size.
    # Since bits can be 0, we need reduced * 2^(k-1) >= table-size at minimum.
    #
    # For nb = k: state >= fp, reduced * 2^k + bits >= fp, min bits=0,
    # so reduced * 2^k >= fp, reduced >= f. True.
    # And reduced * 2^(k-1) < table-size (otherwise k-1 bits would suffice).
    #
    # So the decoder rule is:
    #   if reduced * 2^(k-1) >= table-size: nb = k-1
    #   else: nb = k

    (var nb 0)
    (if (and (> k 0) (>= (* reduced (blshift 1 (- k 1))) table-size))
      (set nb (- k 1))
      (set nb k))

    # Read nb bits and reconstruct the encoder's state
    (var new-state 0)
    (if (> nb 0)
      (do
        (def bits (bitio/read-bits reader nb))
        (set new-state (+ (blshift reduced nb) bits)))
      (set new-state reduced))

    # new-state is the encoder's state before it encoded this symbol,
    # which was in [table-size, 2*table-size).
    # The next decode state is new-state - table-size (the spread table index).
    (set state (- new-state table-size)))

  result)
