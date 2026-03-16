# xxHash
#
# Fast non-cryptographic hash functions designed by Yann Collet.
# XXH32: 32-bit hash used for various integrity checks.
# XXH64: 64-bit hash; lower 32 bits used by zstd for content checksums.
#
# All arithmetic is modular 32-bit (XXH32) or 64-bit (XXH64).
# We use int/u64 throughout since Janet's bitwise ops are 32-bit signed.

(def- mask32 (int/u64 0xFFFFFFFF))

(def- prime1 (int/u64 0x9E3779B1))
(def- prime2 (int/u64 0x85EBCA77))
(def- prime3 (int/u64 0xC2B2AE3D))
(def- prime4 (int/u64 0x27D4EB2F))
(def- prime5 (int/u64 0x165667B1))

(defn- u32 [x]
  "Mask a value to 32 bits."
  (band x mask32))

(defn- u32+ [a b]
  "32-bit addition."
  (u32 (+ a b)))

(defn- u32* [a b]
  "32-bit multiplication."
  (u32 (* a b)))

(defn- rotl32 [v n]
  "32-bit left rotation."
  (def v* (u32 v))
  (u32 (bor (blshift v* n) (brshift v* (- 32 n)))))

(defn- read-u32le [buf pos]
  "Read a 32-bit little-endian value from buf at offset pos."
  (u32 (+ (int/u64 (get buf pos))
          (blshift (int/u64 (get buf (+ pos 1))) 8)
          (blshift (int/u64 (get buf (+ pos 2))) 16)
          (blshift (int/u64 (get buf (+ pos 3))) 24))))

(defn- xxh32-round [acc input]
  "One round of the xxHash32 accumulator update:
   acc = rotl32(acc + input * PRIME2, 13) * PRIME1"
  (def added (u32+ acc (u32* input prime2)))
  (u32* (rotl32 added 13) prime1))

(defn xxhash32
  "Compute XXH32 hash of a buffer. Returns an int/u64 value.
   Optional seed defaults to 0.

   The algorithm has two paths:
   - For inputs >= 16 bytes: four parallel accumulators process 16-byte stripes
   - For inputs < 16 bytes: a single accumulator initialized from seed + PRIME5

   Both paths end with the same finalization: process remaining bytes,
   then apply the avalanche mix (three rounds of multiply-shift-xor)."
  [buf &opt seed]
  (default seed 0)
  (def seed* (int/u64 seed))
  (def len (length buf))
  (var h (int/u64 0))
  (var pos 0)

  (if (>= len 16)
    (do
      # Initialize four accumulators
      (var v1 (u32+ (u32+ seed* prime1) prime2))
      (var v2 (u32+ seed* prime2))
      (var v3 seed*)
      (var v4 (u32 (- seed* prime1)))

      # Process 16-byte stripes
      (def limit (- len 15))
      (while (<= (+ pos 1) limit)
        (set v1 (xxh32-round v1 (read-u32le buf pos)))
        (set v2 (xxh32-round v2 (read-u32le buf (+ pos 4))))
        (set v3 (xxh32-round v3 (read-u32le buf (+ pos 8))))
        (set v4 (xxh32-round v4 (read-u32le buf (+ pos 12))))
        (+= pos 16))

      # Merge accumulators
      (set h (u32+ (rotl32 v1 1)
                    (u32+ (rotl32 v2 7)
                           (u32+ (rotl32 v3 12)
                                  (rotl32 v4 18))))))
    # Short input: skip the stripe processing
    (set h (u32+ seed* prime5)))

  # Add total length
  (set h (u32+ h (int/u64 len)))

  # Process remaining 4-byte chunks
  (while (<= (+ pos 4) len)
    (set h (u32+ h (u32* (read-u32le buf pos) prime3)))
    (set h (u32* (rotl32 h 17) prime4))
    (+= pos 4))

  # Process remaining bytes
  (while (< pos len)
    (set h (u32+ h (u32* (int/u64 (get buf pos)) prime5)))
    (set h (u32* (rotl32 h 11) prime1))
    (++ pos))

  # Avalanche: ensure every bit of the input affects every bit of output
  (set h (u32* (bxor h (brshift h 15)) prime2))
  (set h (u32* (bxor h (brshift h 13)) prime3))
  (set h (bxor h (brshift h 16)))

  h)

# --- XXH64 ---

(def- mask64 (int/u64 "0xFFFFFFFFFFFFFFFF"))
(def- p64-1 (int/u64 "0x9E3779B185EBCA87"))
(def- p64-2 (int/u64 "0xC2B2AE3D27D4EB4F"))
(def- p64-3 (int/u64 "0x165667B19E3779F9"))
(def- p64-4 (int/u64 "0x85EBCA77C2B2AE63"))
(def- p64-5 (int/u64 "0x27D4EB2F165667C5"))

(defn- u64 [x] (band x mask64))
(defn- u64+ [a b] (u64 (+ a b)))
(defn- u64* [a b] (u64 (* a b)))

(defn- rotl64 [v n]
  (def v* (u64 v))
  (u64 (bor (blshift v* n) (brshift v* (- 64 n)))))

(defn- read-u64le [buf pos]
  (u64 (+ (int/u64 (get buf pos))
          (blshift (int/u64 (get buf (+ pos 1))) 8)
          (blshift (int/u64 (get buf (+ pos 2))) 16)
          (blshift (int/u64 (get buf (+ pos 3))) 24)
          (blshift (int/u64 (get buf (+ pos 4))) 32)
          (blshift (int/u64 (get buf (+ pos 5))) 40)
          (blshift (int/u64 (get buf (+ pos 6))) 48)
          (blshift (int/u64 (get buf (+ pos 7))) 56))))

(defn- xxh64-round [acc input]
  (u64* (rotl64 (u64+ acc (u64* input p64-2)) 31) p64-1))

(defn- xxh64-merge-round [acc val]
  (def val* (u64* (rotl64 (u64* val p64-2) 31) p64-1))
  (u64+ (u64* (bxor acc val*) p64-1) p64-4))

(defn xxhash64
  "Compute XXH64 hash of a buffer. Returns an int/u64 value."
  [buf &opt seed]
  (default seed 0)
  (def seed* (int/u64 seed))
  (def len (length buf))
  (var h (int/u64 0))
  (var pos 0)

  (if (>= len 32)
    (do
      (var v1 (u64+ (u64+ seed* p64-1) p64-2))
      (var v2 (u64+ seed* p64-2))
      (var v3 seed*)
      (var v4 (u64 (- seed* p64-1)))

      (def limit (- len 31))
      (while (<= (+ pos 1) limit)
        (set v1 (xxh64-round v1 (read-u64le buf pos)))
        (set v2 (xxh64-round v2 (read-u64le buf (+ pos 8))))
        (set v3 (xxh64-round v3 (read-u64le buf (+ pos 16))))
        (set v4 (xxh64-round v4 (read-u64le buf (+ pos 24))))
        (+= pos 32))

      (set h (u64+ (rotl64 v1 1)
                    (u64+ (rotl64 v2 7)
                           (u64+ (rotl64 v3 12)
                                  (rotl64 v4 18)))))
      (set h (xxh64-merge-round h v1))
      (set h (xxh64-merge-round h v2))
      (set h (xxh64-merge-round h v3))
      (set h (xxh64-merge-round h v4)))
    (set h (u64+ seed* p64-5)))

  (set h (u64+ h (int/u64 len)))

  # Remaining 8-byte chunks
  (while (<= (+ pos 8) len)
    (def k (u64* (rotl64 (u64* (read-u64le buf pos) p64-2) 31) p64-1))
    (set h (u64+ (u64* (rotl64 (bxor h k) 27) p64-1) p64-4))
    (+= pos 8))

  # Remaining 4-byte chunks
  (while (<= (+ pos 4) len)
    (set h (bxor h (u64* (read-u32le buf pos) p64-1)))
    (set h (u64+ (u64* (rotl64 h 23) p64-2) p64-3))
    (+= pos 4))

  # Remaining bytes
  (while (< pos len)
    (set h (bxor h (u64* (int/u64 (get buf pos)) p64-5)))
    (set h (u64* (rotl64 h 11) p64-1))
    (++ pos))

  # Avalanche
  (set h (u64* (bxor h (brshift h 33)) p64-2))
  (set h (u64* (bxor h (brshift h 29)) p64-3))
  (set h (bxor h (brshift h 32)))

  h)
