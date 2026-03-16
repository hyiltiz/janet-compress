# Burrows-Wheeler Transform
#
# The BWT is a reversible permutation that groups together bytes
# that share the same following context. This makes the output
# highly compressible with simple methods (MTF + RLE + Huffman).
#
# Forward transform:
#   1. Conceptually form all cyclic rotations of the input
#   2. Sort them lexicographically
#   3. The output is the last column of the sorted matrix
#   4. Plus the row index where the original string appears
#
# We implement this using prefix doubling with radix sort:
#   O(log N) doubling rounds, each O(N) via counting sort → O(N log N) total.
#
# Inverse transform:
#   Given the last column L and the original row index,
#   reconstruct the input using the LF-mapping in O(N) time.

(defn- build-rotation-array
  "Build a sorted array of cyclic rotation indices using prefix doubling
   with radix sort.

   Each doubling round sorts by the pair (rank[i], rank[(i+k) mod n]).
   Two passes of counting sort (O(N) per round) give O(N log N) total.

   Optimizations over a naive implementation:
   - Pre-allocated scratch arrays reused across rounds (no alloc per round)
   - Inline counting sort (no closure dispatch overhead)
   - Pre-computed secondary keys avoid repeated modular arithmetic"
  [data]
  (def n (length data))
  (when (= n 0) (break @[]))
  (when (= n 1) (break @[0]))

  # Working arrays — allocated once, reused every round
  (var sa (array/new-filled n 0))
  (var sa2 (array/new-filled n 0))   # scratch for sort output
  (def rank (array/new-filled n 0))
  (def tmp (array/new-filled n 0))
  (def key2 (array/new-filled n 0))  # precomputed secondary keys

  # Initialize: rank = byte value, sa = identity
  (for i 0 n
    (put sa i i)
    (put rank i (get data i)))

  # We need a counts array sized to max-key. 256 for initial round,
  # then up to N for subsequent rounds. Allocate at max.
  (def counts (array/new-filled (max 257 (+ n 1)) 0))

  # --- Inline counting sort ---
  # Sort sa by keys[sa[i]], writing result to sa2.
  # keys is an array, max-key is the exclusive upper bound.
  # After the sort, swap sa and sa2.
  (defn- csort [keys max-key]
    # Zero counts
    (for j 0 max-key (put counts j 0))
    # Count occurrences
    (for i 0 n
      (def k (get keys (get sa i)))
      (put counts k (+ (get counts k) 1)))
    # Prefix sum
    (var total 0)
    (for j 0 max-key
      (def c (get counts j))
      (put counts j total)
      (+= total c))
    # Scatter
    (for i 0 n
      (def idx (get sa i))
      (def k (get keys idx))
      (put sa2 (get counts k) idx)
      (put counts k (+ (get counts k) 1)))
    # Swap sa and sa2
    (def t sa)
    (set sa sa2)
    (set sa2 t))

  # Initial sort by byte value
  (csort rank 256)

  # Assign initial ranks from sorted order
  (put tmp (get sa 0) 0)
  (for i 1 n
    (def prev (get sa (- i 1)))
    (def curr (get sa i))
    (if (= (get rank curr) (get rank prev))
      (put tmp curr (get tmp prev))
      (put tmp curr (+ (get tmp prev) 1))))
  (for i 0 n (put rank i (get tmp i)))

  # Prefix doubling
  (var k 1)
  (while (< k n)
    (def max-rank (+ (get rank (get sa (- n 1))) 1))
    (when (= max-rank n) (break))

    # Precompute secondary keys: key2[i] = rank[(i+k) mod n]
    # This avoids repeated modular arithmetic inside the sort.
    (if (< k n)
      (do
        (for i 0 (- n k)
          (put key2 i (get rank (+ i k))))
        (for i (- n k) n
          (put key2 i (get rank (- (+ i k) n)))))
      (for i 0 n
        (put key2 i (get rank (% (+ i k) n)))))

    # Two-pass radix sort: secondary key first (stable), then primary
    (csort key2 max-rank)
    (csort rank max-rank)

    # Recompute ranks
    (put tmp (get sa 0) 0)
    (for i 1 n
      (def prev (get sa (- i 1)))
      (def curr (get sa i))
      (if (and (= (get rank curr) (get rank prev))
               (= (get key2 curr) (get key2 prev)))
        (put tmp curr (get tmp prev))
        (put tmp curr (+ (get tmp prev) 1))))
    (for i 0 n (put rank i (get tmp i)))

    (set k (* k 2)))

  sa)

(defn forward
  "Apply the forward BWT to a data buffer.
   Returns {:data buffer :index number} where index is the position
   of the original string in the sorted rotation matrix."
  [data]
  (def n (length data))
  (when (= n 0) (break {:data @"" :index 0}))

  (def sa (build-rotation-array data))
  (def out (buffer/new n))
  (var original-index 0)

  (for i 0 n
    (def pos (if (= (get sa i) 0) (- n 1) (- (get sa i) 1)))
    (buffer/push-byte out (get data pos))
    (when (= (get sa i) 0)
      (set original-index i)))

  {:data out :index original-index})

(defn inverse
  "Reverse the BWT given the last column and the original row index.
   Uses the LF-mapping: for each position i in the last column L,
   LF[i] gives the position in the first column F that corresponds
   to the same row of the rotation matrix.

   The reconstruction follows the chain:
     output[n-1-k] = L[T^k(index)]
   where T is the LF-mapping."
  [last-col index]
  (def n (length last-col))
  (when (= n 0) (break @""))

  (def counts (array/new-filled 256 0))
  (each b last-col
    (put counts b (+ (get counts b) 1)))

  (def cumul (array/new-filled 256 0))
  (var total 0)
  (for c 0 256
    (put cumul c total)
    (+= total (get counts c)))

  (def lf (array/new-filled n 0))
  (set total 0)
  (for c 0 256
    (put cumul c total)
    (+= total (get counts c)))

  (for i 0 n
    (def c (get last-col i))
    (put lf i (get cumul c))
    (put cumul c (+ (get cumul c) 1)))

  (def out (buffer/new n))
  (for _ 0 n (buffer/push-byte out 0))
  (var pos index)
  (for i 0 n
    (put out (- n 1 i) (get last-col pos))
    (set pos (get lf pos)))

  out)
