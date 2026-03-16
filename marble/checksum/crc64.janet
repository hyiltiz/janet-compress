# CRC64
#
# Cyclic Redundancy Check, 64-bit, used by xz.
#
# Same approach as CRC32 but with a 64-bit polynomial.
# Generator polynomial: 0xC96C5795D7870F42 (ECMA-182, reflected form)
#
# All arithmetic uses int/u64 because 64-bit values far exceed
# Janet's 32-bit signed bitwise operation limit.

(def- polynomial (int/u64 "0xC96C5795D7870F42"))

(defn- make-crc64-table
  "Generate the 256-entry CRC64 lookup table.
   Each entry crc-table[i] is the CRC of the single byte i,
   using the reflected (LSB-first) algorithm."
  []
  (def tbl (array/new 256))
  (for i 0 256
    (var crc (int/u64 i))
    (for _ 0 8
      (if (= (int/u64 1) (band crc (int/u64 1)))
        (set crc (bxor (brshift crc 1) polynomial))
        (set crc (brshift crc 1))))
    (array/push tbl crc))
  tbl)

(def crc64-table
  "Precomputed CRC64 lookup table (256 entries)."
  (make-crc64-table))

(defn init
  "Return the initial CRC64 state (all bits set)."
  []
  (int/u64 "0xFFFFFFFFFFFFFFFF"))

(defn update
  "Update a running CRC64 with additional bytes from buf.
   Returns the new CRC state.

   The algorithm: for each byte b in the input,
     crc = table[(crc XOR b) AND 0xFF] XOR (crc >> 8)"
  [crc buf &opt start end]
  (default start 0)
  (default end (length buf))
  (var c crc)
  (for i start end
    (def b (int/u64 (get buf i)))
    (def index (int/to-number (band (bxor c b) (int/u64 0xFF))))
    (set c (bxor (get crc64-table index) (brshift c 8))))
  c)

(defn finish
  "Finalize a CRC64 value by inverting all bits."
  [crc]
  (bxor crc (int/u64 "0xFFFFFFFFFFFFFFFF")))

(defn crc64
  "Compute the CRC64 of a buffer in one call."
  [buf]
  (finish (update (init) buf)))
