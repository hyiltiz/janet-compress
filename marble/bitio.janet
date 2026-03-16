# Bit-level I/O
#
# Compression algorithms operate on individual bits, not bytes.
# This module provides bit readers and writers in two modes:
#
#   LSB (least-significant-bit first): bits pack from bit 0 upward
#     within each byte. Used by DEFLATE and zstd.
#
#   MSB (most-significant-bit first): bits pack from bit 7 downward
#     within each byte. Used by bzip2.
#
# Janet's bitwise operations (blshift, brshift, bor, band, bxor)
# work on 32-bit signed integers. To avoid overflow, the accumulator
# is kept to at most 24 bits (3 bytes), refilling one byte at a time.

# --- Bit Reader ---

(defn make-reader
  "Create a bit reader over a byte buffer.
   mode is :lsb (default) or :msb."
  [buf &opt mode]
  (default mode :lsb)
  @{:buf buf
    :pos 0        # byte position in buf
    :acc 0        # bit accumulator (kept <= 24 bits)
    :nbits 0      # number of valid bits in acc
    :mode mode})

(defn- ensure-bits-lsb
  "Ensure at least n bits are available in the LSB accumulator."
  [reader n]
  (while (and (< (reader :nbits) n)
              (< (reader :pos) (length (reader :buf))))
    (def byte-val (get (reader :buf) (reader :pos)))
    (put reader :acc (bor (reader :acc) (blshift byte-val (reader :nbits))))
    (put reader :nbits (+ (reader :nbits) 8))
    (put reader :pos (+ (reader :pos) 1))))

(defn- ensure-bits-msb
  "Ensure at least n bits are available in the MSB accumulator."
  [reader n]
  (while (and (< (reader :nbits) n)
              (< (reader :pos) (length (reader :buf))))
    (def byte-val (get (reader :buf) (reader :pos)))
    (put reader :acc (bor (blshift (reader :acc) 8) byte-val))
    (put reader :nbits (+ (reader :nbits) 8))
    (put reader :pos (+ (reader :pos) 1))))

(defn read-bits
  "Read n bits from the reader, returning an integer.
   n must be <= 25 (to stay within 32-bit signed range).
   For LSB mode, the first bit read becomes bit 0 of the result.
   For MSB mode, the first bit read becomes the highest bit of the result."
  [reader n]
  (assert (<= n 25) "cannot read more than 25 bits at once")
  (if (= (reader :mode) :lsb)
    (do
      (ensure-bits-lsb reader n)
      (assert (>= (reader :nbits) n)
              (string "not enough bits: need " n " have " (reader :nbits)))
      (def mask (- (blshift 1 n) 1))
      (def result (band (reader :acc) mask))
      (put reader :acc (brshift (reader :acc) n))
      (put reader :nbits (- (reader :nbits) n))
      result)
    (do
      (ensure-bits-msb reader n)
      (assert (>= (reader :nbits) n)
              (string "not enough bits: need " n " have " (reader :nbits)))
      (def shift (- (reader :nbits) n))
      (def mask (- (blshift 1 n) 1))
      (def result (band (brshift (reader :acc) shift) mask))
      (put reader :acc (band (reader :acc) (- (blshift 1 shift) 1)))
      (put reader :nbits shift)
      result)))

(defn peek-bits
  "Peek at the next n bits without consuming them."
  [reader n]
  (if (= (reader :mode) :lsb)
    (do
      (ensure-bits-lsb reader n)
      (band (reader :acc) (- (blshift 1 n) 1)))
    (do
      (ensure-bits-msb reader n)
      (def shift (- (reader :nbits) n))
      (band (brshift (reader :acc) shift) (- (blshift 1 n) 1)))))

(defn align-byte
  "Skip to the next byte boundary, discarding partial bits."
  [reader]
  (def rem (% (reader :nbits) 8))
  (when (> rem 0)
    (if (= (reader :mode) :lsb)
      (do
        (put reader :acc (brshift (reader :acc) rem))
        (put reader :nbits (- (reader :nbits) rem)))
      (do
        (put reader :nbits (- (reader :nbits) rem))
        (put reader :acc (band (reader :acc)
                               (- (blshift 1 (reader :nbits)) 1)))))))

(defn read-byte
  "Read a single aligned byte. Discards any partial bits."
  [reader]
  (align-byte reader)
  (read-bits reader 8))

(defn bytes-remaining
  "Approximate number of unread bytes remaining."
  [reader]
  (+ (math/floor (/ (reader :nbits) 8))
     (- (length (reader :buf)) (reader :pos))))

# --- Bit Writer ---

(defn make-writer
  "Create a bit writer that appends to an output buffer.
   mode is :lsb (default) or :msb."
  [&opt buf mode]
  (default buf @"")
  (default mode :lsb)
  @{:out buf
    :acc 0
    :nbits 0
    :mode mode})

(defn- flush-acc
  "Write complete bytes from the accumulator to output."
  [writer]
  (if (= (writer :mode) :lsb)
    (while (>= (writer :nbits) 8)
      (buffer/push-byte (writer :out) (band (writer :acc) 0xFF))
      (put writer :acc (brshift (writer :acc) 8))
      (put writer :nbits (- (writer :nbits) 8)))
    (while (>= (writer :nbits) 8)
      (def shift (- (writer :nbits) 8))
      (buffer/push-byte (writer :out) (band (brshift (writer :acc) shift) 0xFF))
      (put writer :nbits shift)
      (put writer :acc (band (writer :acc) (- (blshift 1 shift) 1))))))

(defn write-bits
  "Write n bits of val to the writer.
   n must be <= 25 (to stay within 32-bit signed range)."
  [writer val n]
  (assert (<= n 25) "cannot write more than 25 bits at once")
  (def masked-val (band val (- (blshift 1 n) 1)))
  (if (= (writer :mode) :lsb)
    (do
      (put writer :acc (bor (writer :acc) (blshift masked-val (writer :nbits))))
      (put writer :nbits (+ (writer :nbits) n)))
    (do
      (put writer :acc (bor (blshift (writer :acc) n) masked-val))
      (put writer :nbits (+ (writer :nbits) n))))
  (flush-acc writer))

(defn write-byte
  "Write a single byte (8 bits)."
  [writer byte]
  (write-bits writer byte 8))

(defn flush-writer
  "Flush any remaining partial byte to output.
   For LSB: pads with zero bits on the high side.
   For MSB: pads with zero bits on the low side."
  [writer]
  (when (> (writer :nbits) 0)
    (if (= (writer :mode) :lsb)
      (buffer/push-byte (writer :out) (band (writer :acc) 0xFF))
      (let [shift (- 8 (writer :nbits))]
        (buffer/push-byte (writer :out)
                          (band (blshift (writer :acc) shift) 0xFF)))))
  (put writer :acc 0)
  (put writer :nbits 0)
  (writer :out))

(defn writer-output
  "Get the output buffer from a writer."
  [writer]
  (writer :out))
