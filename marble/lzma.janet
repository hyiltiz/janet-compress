# Simplified LZMA Codec
#
# LZMA combines LZ77 match finding with range coding for entropy.
# This simplified implementation demonstrates the core concept:
#   1. Find LZ77 matches (literal bytes or distance/length pairs)
#   2. Encode each token with the range coder using adaptive probabilities
#
# The encoding format (self-defined, not interoperable with standard LZMA):
#   - A flag bit per token: 0 = literal, 1 = match
#   - Literal: 8 bits via range coder
#   - Match: distance (16 bits) + length-3 (8 bits) via range coder
#
# The uncompressed size is stored as a 4-byte little-endian prefix
# so the decompressor knows when to stop.

(import ./rangecoder :as rc)
(import ./lz)

(def- MAX-DIST 65536)
(def- MAX-LEN 258)
(def- MIN-MATCH 3)

(defn- write-u32le
  "Write a 32-bit value as 4 little-endian bytes."
  [buf val]
  (def v (math/floor val))
  (buffer/push-byte buf (% v 256))
  (buffer/push-byte buf (% (math/floor (/ v 256)) 256))
  (buffer/push-byte buf (% (math/floor (/ v 65536)) 256))
  (buffer/push-byte buf (% (math/floor (/ v 16777216)) 256)))

(defn- read-u32le
  "Read a 32-bit little-endian value from buf at offset pos."
  [buf pos]
  (+ (get buf pos)
     (* (get buf (+ pos 1)) 256)
     (* (get buf (+ pos 2)) 65536)
     (* (get buf (+ pos 3)) 16777216)))

(defn compress
  "Compress data using simplified LZMA.
   Returns a buffer containing the compressed data."
  [data]
  (def out @"")

  # Write uncompressed size as 4-byte LE header
  (write-u32le out (length data))

  (when (= (length data) 0)
    (break out))

  # Run LZ77 match finding
  (def lz-opts {:window-size MAX-DIST
                :min-match MIN-MATCH
                :max-match MAX-LEN
                :max-chain 64
                :hash-bits 15})
  (def tokens (lz/compress data lz-opts))

  # Set up range encoder and probability models
  (def enc (rc/make-encoder))

  # One flag prob per token position (is-match)
  # We reuse a single adaptive probability for the is-match flag
  (def flag-prob @[1024])

  # 8 bit-probs for literal bytes (shared across all literals for adaptivity)
  (def lit-probs (array/new 8))
  (for _ 0 8
    (array/push lit-probs @[1024]))

  # 16 bit-probs for distance (2 bytes, MSB first)
  (def dist-probs (array/new 16))
  (for _ 0 16
    (array/push dist-probs @[1024]))

  # 8 bit-probs for length
  (def len-probs (array/new 8))
  (for _ 0 8
    (array/push len-probs @[1024]))

  # Encode each token
  (each token tokens
    (case (token 0)
      :lit
      (do
        (rc/encode-bit enc flag-prob 0)
        (rc/encode-byte enc lit-probs (token 1)))

      :match
      (let [dist (token 1)
            mlen (token 2)]
        (rc/encode-bit enc flag-prob 1)
        # Encode distance as 16 bits MSB first
        (def d (- dist 1))  # 0-based
        (for i 0 16
          (def bit-pos (- 15 i))
          (def bit (band (brshift d bit-pos) 1))
          (rc/encode-bit enc (get dist-probs i) bit))
        # Encode length-MIN_MATCH as 8 bits MSB first
        (def l (- mlen MIN-MATCH))
        (for i 0 8
          (def bit-pos (- 7 i))
          (def bit (band (brshift l bit-pos) 1))
          (rc/encode-bit enc (get len-probs i) bit)))))

  (def coded (rc/finish-encoder enc))
  (buffer/push out coded)
  out)

(defn decompress
  "Decompress simplified LZMA data. Returns the decompressed buffer."
  [data]
  (assert (>= (length data) 4) "LZMA data too short")

  (def orig-size (read-u32le data 0))
  (assert (<= orig-size 268435456) "LZMA uncompressed size exceeds 256MB limit")
  (when (= orig-size 0)
    (break @""))

  (def coded (buffer/slice data 4))
  (def dec (rc/make-decoder coded))
  (def output @"")

  (def flag-prob @[1024])
  (def lit-probs (array/new 8))
  (for _ 0 8
    (array/push lit-probs @[1024]))
  (def dist-probs (array/new 16))
  (for _ 0 16
    (array/push dist-probs @[1024]))
  (def len-probs (array/new 8))
  (for _ 0 8
    (array/push len-probs @[1024]))

  (while (< (length output) orig-size)
    (def is-match (rc/decode-bit dec flag-prob))
    (if (= is-match 0)
      (do
        # Literal
        (def byte-val (rc/decode-byte dec lit-probs))
        (buffer/push-byte output byte-val))
      (do
        # Match: decode 16-bit distance
        (var d 0)
        (for i 0 16
          (def bit (rc/decode-bit dec (get dist-probs i)))
          (set d (bor (blshift d 1) bit)))
        (def dist (+ d 1))  # 1-based
        # Decode 8-bit length
        (var l 0)
        (for i 0 8
          (def bit (rc/decode-bit dec (get len-probs i)))
          (set l (bor (blshift l 1) bit)))
        (def mlen (+ l MIN-MATCH))
        # Copy from output
        (for i 0 mlen
          (def src (- (length output) dist))
          (buffer/push-byte output (get output src))))))

  output)
