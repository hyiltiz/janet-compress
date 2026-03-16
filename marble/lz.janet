# LZ77 Match Finder
#
# LZ77 compression works by replacing repeated sequences with
# back-references: (distance, length) pairs pointing to an earlier
# occurrence of the same bytes in a sliding window.
#
# This module implements a hash-chain match finder:
#   1. Hash each position's first 3 bytes
#   2. Chain positions with the same hash together
#   3. To find a match, walk the chain comparing bytes
#
# Parameters:
#   window-size: how far back we look (32KB for DEFLATE)
#   min-match: minimum match length (3 for DEFLATE)
#   max-match: maximum match length (258 for DEFLATE)
#   max-chain: maximum chain depth to search (speed/ratio tradeoff)

(def default-opts
  {:window-size 32768    # 32KB for DEFLATE
   :min-match 3
   :max-match 258
   :max-chain 64
   :hash-bits 15})       # 2^15 = 32768 hash buckets

(defn make-state
  "Create a new LZ77 match finder state."
  [&opt opts]
  (def o (merge default-opts (or opts {})))
  (def hash-size (blshift 1 (o :hash-bits)))
  @{:window-size (o :window-size)
    :min-match (o :min-match)
    :max-match (o :max-match)
    :max-chain (o :max-chain)
    :hash-bits (o :hash-bits)
    :hash-size hash-size
    # head[hash] = most recent position with this hash, or -1
    :head (array/new-filled hash-size -1)
    # prev[pos % window-size] = previous position with same hash
    :prev (array/new-filled (o :window-size) -1)})

(defn- compute-hash
  "Hash 3 bytes starting at position pos in data.
   Returns a hash in [0, hash-size)."
  [data pos hash-bits]
  (when (>= (+ pos 2) (length data))
    (break nil))
  (def h (bxor (get data pos)
               (blshift (get data (+ pos 1)) 5)
               (blshift (get data (+ pos 2)) 10)))
  (band h (- (blshift 1 hash-bits) 1)))

(defn- insert-hash
  "Insert position into the hash chain."
  [state data pos]
  (def h (compute-hash data pos (state :hash-bits)))
  (when h
    (def ws (state :window-size))
    (def slot (% pos ws))
    (put (state :prev) slot (get (state :head) h))
    (put (state :head) h pos)))

(defn- match-length
  "Count how many bytes match starting at positions a and b in data,
   up to max-len bytes."
  [data a b max-len]
  (def limit (min max-len (- (length data) (max a b))))
  (var len 0)
  (while (and (< len limit)
              (= (get data (+ a len)) (get data (+ b len))))
    (++ len))
  len)

(defn find-match
  "Find the best match for position pos in data.
   Returns {:dist distance :len length} or nil if no match found."
  [state data pos]
  (def min-m (state :min-match))
  (def max-m (min (state :max-match) (- (length data) pos)))
  (when (< max-m min-m) (break nil))

  (def h (compute-hash data pos (state :hash-bits)))
  (when (nil? h) (break nil))

  (var best-dist 0)
  (var best-len 0)
  (var chain-pos (get (state :head) h))
  (var chain-count 0)
  (def max-chain (state :max-chain))
  (def ws (state :window-size))

  (while (and (>= chain-pos 0)
              (< chain-count max-chain)
              (>= (- pos chain-pos) 1)
              (<= (- pos chain-pos) ws))
    (def dist (- pos chain-pos))
    (def mlen (match-length data chain-pos pos max-m))
    (when (and (>= mlen min-m) (> mlen best-len))
      (set best-len mlen)
      (set best-dist dist)
      # Stop early if we found a very long match
      (when (>= best-len max-m) (break)))
    (set chain-pos (get (state :prev) (% chain-pos ws)))
    (++ chain-count))

  (if (> best-len 0)
    {:dist best-dist :len best-len}
    nil))

(defn compress
  "Run LZ77 on the input data, producing a sequence of tokens.
   Each token is either:
     [:lit byte]        — a literal byte
     [:match dist len]  — a back-reference
   Returns an array of tokens."
  [data &opt opts]
  (def state (make-state opts))
  (def tokens @[])
  (var pos 0)
  (def n (length data))

  (while (< pos n)
    (def m (find-match state data pos))
    (if (and m (>= (m :len) (state :min-match)))
      (do
        # Emit match token
        (array/push tokens [:match (m :dist) (m :len)])
        # Insert all positions covered by the match into hash chains
        (for i pos (+ pos (m :len))
          (insert-hash state data i))
        (+= pos (m :len)))
      (do
        # Emit literal
        (array/push tokens [:lit (get data pos)])
        (insert-hash state data pos)
        (++ pos))))

  tokens)
