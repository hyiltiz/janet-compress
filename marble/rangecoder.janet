# Range Coder
#
# An arithmetic coding variant used by LZMA. Encodes symbols as
# sub-intervals of [0, 2^32), normalizing (shifting out bytes)
# whenever the range shrinks below 2^24.
#
# Probabilities are 11-bit values in [0, 2048] where 2048 = 100%.
# A probability of 1024 means 50/50. Adaptation after each bit:
#   bit=0: prob += (2048 - prob) >> 5
#   bit=1: prob -= prob >> 5
#
# All state values use int/u64 to avoid 32-bit signed overflow.

(def- TOP (int/u64 "0x1000000"))       # 2^24, normalization threshold
(def- FULL (int/u64 "0x100000000"))    # 2^32, full range
(def- MASK32 (int/u64 "0xFFFFFFFF"))   # 32-bit mask
(def- HALF-PROB 1024)                  # 50% probability (11-bit)
(def- PROB-BITS 11)                    # probability resolution

# --- Encoder ---

(defn make-encoder
  "Create a new range encoder that writes to an output buffer."
  [&opt buf]
  (default buf @"")
  @{:low (int/u64 0)
    :range MASK32
    :cache 0
    :cache-size 1
    :out buf})

(defn- enc-shift-low
  "Output bytes from the high end of low, handling carry propagation.
   Uses the cache/cache-size mechanism from LZMA SDK to handle
   the carry ambiguity when the top byte might overflow."
  [enc]
  (def low (enc :low))
  # Check if low < 0xFF000000 or if low >= 0x100000000 (carry occurred)
  (def overflow (>= low FULL))
  (if (or (< low (int/u64 "0xFF000000")) overflow)
    (do
      (def carry (if overflow 1 0))
      # Output cached byte + carry
      (buffer/push-byte (enc :out) (band (+ (enc :cache) carry) 0xFF))
      # Output any additional 0xFF bytes that were deferred
      (var cs (- (enc :cache-size) 1))
      (def fill (band (+ 0xFF carry) 0xFF))
      (while (> cs 0)
        (buffer/push-byte (enc :out) fill)
        (-- cs))
      # New cache is the current top byte
      (put enc :cache (band (int/to-number (brshift low 24)) 0xFF))
      (put enc :cache-size 1))
    # low is in [0xFF000000, 0x100000000): defer this byte
    (put enc :cache-size (+ (enc :cache-size) 1)))
  # Shift low left by 8, keep only lower 32 bits
  (put enc :low (band (blshift low 8) MASK32)))

(defn- enc-normalize
  "Shift out bytes when range drops below 2^24."
  [enc]
  (while (< (enc :range) TOP)
    (enc-shift-low enc)
    (put enc :range (band (blshift (enc :range) 8) MASK32))))

(defn encode-bit
  "Encode a single bit (0 or 1) given a probability model.
   prob is a mutable array [p] where p is the 11-bit probability of 0.
   Returns the (mutated) encoder."
  [enc prob bit]
  (def p (get prob 0))
  (def r (enc :range))
  # bound = (range >> 11) * prob
  (def bound (* (brshift r PROB-BITS) (int/u64 p)))
  (if (= bit 0)
    (do
      (put enc :range bound)
      (put prob 0 (+ p (brshift (- 2048 p) 5))))
    (do
      (put enc :low (+ (enc :low) bound))
      (put enc :range (- r bound))
      (put prob 0 (- p (brshift p 5)))))
  (enc-normalize enc)
  enc)

(defn finish-encoder
  "Flush the encoder state, writing remaining bytes."
  [enc]
  (for _ 0 5
    (enc-shift-low enc))
  (enc :out))

# --- Decoder ---

(defn make-decoder
  "Create a new range decoder reading from a byte buffer.
   The decoder tracks code and range only (no low)."
  [buf]
  (def dec @{:range MASK32
             :code (int/u64 0)
             :buf buf
             :pos 0})
  # Initialize code from first 5 bytes (matching the 5 flush bytes)
  (for _ 0 5
    (def b (if (< (dec :pos) (length buf))
             (get buf (dec :pos))
             0))
    (put dec :code (bor (band (blshift (dec :code) 8) MASK32) (int/u64 b)))
    (put dec :pos (+ (dec :pos) 1)))
  dec)

(defn- dec-normalize
  "Refill the code register when range drops below 2^24."
  [dec]
  (while (< (dec :range) TOP)
    (def b (if (< (dec :pos) (length (dec :buf)))
             (get (dec :buf) (dec :pos))
             0))
    (put dec :code (bor (band (blshift (dec :code) 8) MASK32) (int/u64 b)))
    (put dec :range (band (blshift (dec :range) 8) MASK32))
    (put dec :pos (+ (dec :pos) 1))))

(defn decode-bit
  "Decode a single bit given a probability model.
   prob is a mutable array [p] where p is the 11-bit probability of 0.
   Returns 0 or 1."
  [dec prob]
  (def p (get prob 0))
  (def r (dec :range))
  (def bound (* (brshift r PROB-BITS) (int/u64 p)))
  (if (< (dec :code) bound)
    (do
      # bit = 0
      (put dec :range bound)
      (put prob 0 (+ p (brshift (- 2048 p) 5)))
      (dec-normalize dec)
      0)
    (do
      # bit = 1
      (put dec :code (- (dec :code) bound))
      (put dec :range (- r bound))
      (put prob 0 (- p (brshift p 5)))
      (dec-normalize dec)
      1)))

# --- Convenience: encode/decode a byte as 8 bits ---

(defn encode-byte
  "Encode a byte using 8 probability models (one per bit, MSB first)."
  [enc probs byte-val]
  (for i 0 8
    (def bit-pos (- 7 i))
    (def bit (band (brshift byte-val bit-pos) 1))
    (encode-bit enc (get probs i) bit)))

(defn decode-byte
  "Decode a byte using 8 probability models (one per bit, MSB first)."
  [dec probs]
  (var val 0)
  (for i 0 8
    (def bit (decode-bit dec (get probs i)))
    (set val (bor (blshift val 1) bit)))
  val)

(defn make-byte-probs
  "Create 8 probability models for encoding/decoding one byte position,
   each initialized to 50%."
  []
  (def probs (array/new 8))
  (for _ 0 8
    (array/push probs @[HALF-PROB]))
  probs)
