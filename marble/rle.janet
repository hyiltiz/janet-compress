# Run-Length Encoding (bzip2 variants)
#
# bzip2 uses two distinct RLE stages:
#
# RLE1 (before BWT): replaces runs of 4+ identical bytes.
#   If byte B appears N times consecutively (N >= 4),
#   emit BBBB followed by (N-4) as a single count byte.
#   Maximum run: 4 + 255 = 259 bytes.
#
# RLE2 (after MTF): encodes runs of zeros using RUNA/RUNB symbols.
#   This is a bijective base-2 coding where RUNA=1, RUNB=2:
#     1 zero  → RUNA            (1)
#     2 zeros → RUNB            (2)
#     3 zeros → RUNA RUNA       (1+2=3)
#     4 zeros → RUNB RUNA       (2+2=4)
#     5 zeros → RUNA RUNB       (1+4=5)
#   The value is sum of (symbol * 2^position) where RUNA=1, RUNB=2.

(def RUNA 0)
(def RUNB 1)

# --- RLE1: run-length encoding of repeated bytes ---

(defn rle1-encode
  "Apply bzip2 RLE1 encoding: runs of 4+ identical bytes become
   4 copies followed by a repeat count byte (0-255)."
  [data]
  (def out @"")
  (def n (length data))
  (var i 0)
  (while (< i n)
    (def b (get data i))
    (var run 1)
    (while (and (< (+ i run) n)
                (= (get data (+ i run)) b)
                (< run 259))
      (++ run))
    (if (>= run 4)
      (do
        # Emit 4 copies then the count of additional repeats
        (for _ 0 4 (buffer/push-byte out b))
        (buffer/push-byte out (- run 4))
        (+= i run))
      (do
        # Emit the bytes as-is
        (for j 0 run (buffer/push-byte out b))
        (+= i run))))
  out)

(defn rle1-decode
  "Decode bzip2 RLE1: after 4 identical bytes, the next byte is a
   repeat count for additional copies."
  [data]
  (def out @"")
  (def n (length data))
  (var i 0)
  (while (< i n)
    (def b (get data i))
    (buffer/push-byte out b)
    (++ i)
    # Check if we have 4 identical bytes in a row
    (var run-count 1)
    (while (and (< i n) (< run-count 4) (= (get data i) b))
      (buffer/push-byte out b)
      (++ run-count)
      (++ i))
    (when (and (= run-count 4) (< i n))
      # Next byte is the repeat count
      (def extra (get data i))
      (++ i)
      (for _ 0 extra (buffer/push-byte out b))))
  out)

# --- RLE2: zero-run encoding with RUNA/RUNB ---

(defn rle2-encode
  "Encode MTF output: runs of zeros become RUNA/RUNB sequences.
   Non-zero values are incremented by 1 (to make room for RUNA/RUNB
   at positions 0 and 1 in the Huffman alphabet).
   Returns an array of symbols."
  [data]
  (def out @[])
  (def n (length data))
  (var i 0)
  (while (< i n)
    (if (= (get data i) 0)
      (do
        # Count consecutive zeros
        (var zero-count 0)
        (while (and (< i n) (= (get data i) 0))
          (++ zero-count)
          (++ i))
        # Encode zero-count as bijective base-2 using RUNA(=1) and RUNB(=2)
        (var count zero-count)
        (while (> count 0)
          (if (= (% count 2) 1)
            (do (array/push out RUNA) (set count (math/floor (/ (- count 1) 2))))
            (do (array/push out RUNB) (set count (math/floor (/ (- count 2) 2)))))))
      (do
        # Non-zero: increment by 1 to shift past RUNA/RUNB
        (array/push out (+ (get data i) 1))
        (++ i))))
  out)

(defn rle2-decode
  "Decode RUNA/RUNB sequences back to zero runs.
   Symbols > 1 are decremented by 1 to restore original MTF values.
   Returns a buffer of bytes."
  [symbols]
  (def out @"")
  (def n (length symbols))
  (var i 0)
  (while (< i n)
    (def sym (get symbols i))
    (if (or (= sym RUNA) (= sym RUNB))
      (do
        # Collect the RUNA/RUNB sequence
        (var zero-count 0)
        (var power 1)
        (while (and (< i n) (or (= (get symbols i) RUNA) (= (get symbols i) RUNB)))
          (if (= (get symbols i) RUNA)
            (+= zero-count (* 1 power))
            (+= zero-count (* 2 power)))
          (set power (* power 2))
          (++ i))
        # Emit that many zeros
        (for _ 0 zero-count
          (buffer/push-byte out 0)))
      (do
        # Non-zero symbol: decrement by 1
        (buffer/push-byte out (- sym 1))
        (++ i))))
  out)
