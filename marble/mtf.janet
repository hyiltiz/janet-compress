# Move-to-Front Transform
#
# MTF converts byte values based on their recency of use.
# It maintains an ordered list of all possible byte values.
# For each input byte:
#   1. Output its position in the list
#   2. Move that byte to the front of the list
#
# This is useful after BWT, where runs of the same byte are common.
# A run of byte B produces: [position, 0, 0, 0, ...]
# because after the first occurrence, B is at position 0.
# The many zeros are then efficiently coded by RLE2.
#
# We maintain a reverse index (byte → position) alongside the
# forward list (position → byte) so that finding a byte's position
# is O(1) instead of O(alphabet).

(defn encode
  "Apply Move-to-Front transform. Returns a buffer of indices.
   If init-list is provided, use it as the initial symbol list
   (bzip2 uses only the bytes present in the block)."
  [data &opt init-list]
  (def out (buffer/new (length data)))
  (def symbols
    (if init-list
      (array/slice init-list)
      (do (def s (array/new 256))
          (for i 0 256 (array/push s i))
          s)))
  (def n-sym (length symbols))

  # Build reverse index: byte-value → position in list
  (def pos-of (array/new-filled 256 -1))
  (for i 0 n-sym
    (put pos-of (get symbols i) i))

  (each byte data
    # O(1) lookup of position
    (def pos (get pos-of byte))
    (buffer/push-byte out pos)
    # Move to front: shift elements at positions 0..pos-1 right by 1
    (when (> pos 0)
      (loop [i :down-to [pos 1]]
        (def prev (get symbols (- i 1)))
        (put symbols i prev)
        (put pos-of prev i))
      (put symbols 0 byte)
      (put pos-of byte 0)))

  out)

(defn decode
  "Reverse the Move-to-Front transform. Returns a buffer of bytes.
   If init-list is provided, use it as the initial symbol list."
  [data &opt init-list]
  (def out (buffer/new (length data)))
  (def symbols
    (if init-list
      (array/slice init-list)
      (do (def s (array/new 256))
          (for i 0 256 (array/push s i))
          s)))

  (each idx data
    (def val (get symbols idx))
    (buffer/push-byte out val)
    # Move to front
    (when (> idx 0)
      (loop [i :down-to [idx 1]]
        (put symbols i (get symbols (- i 1))))
      (put symbols 0 val)))

  out)
