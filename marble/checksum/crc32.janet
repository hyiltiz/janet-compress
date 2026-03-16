# CRC32
#
# Cyclic Redundancy Check, 32-bit.
#
# Two variants:
#   Reflected (LSB-first): polynomial 0xEDB88320. Used by gzip, ZIP, PNG, xz.
#   Normal (MSB-first): polynomial 0x04C11DB7. Used by bzip2.
# and computes the remainder when divided by a fixed generator polynomial.
# Rather than doing bitwise polynomial division, we precompute a 256-entry
# lookup table so each input byte requires just one table lookup and XOR.
#
# Generator polynomial: 0xEDB88320 (bit-reflected form of 0x04C11DB7)
# This is the standard CRC32 used by Ethernet, ZIP, gzip, PNG, etc.
#
# All arithmetic uses int/u64 because CRC32 values can exceed 2^31,
# which is the limit for Janet's bitwise operations on plain numbers.

(def- polynomial (int/u64 0xEDB88320))

(defn- make-crc32-table
  "Generate the 256-entry CRC32 lookup table.
   Each entry crc-table[i] is the CRC of the single byte i.
   Uses the reflected (LSB-first) algorithm:
     for each bit of byte i, if the low bit of the running CRC is 1,
     shift right and XOR with the polynomial; otherwise just shift right."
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

(def crc32-table
  "Precomputed CRC32 lookup table (256 entries)."
  (make-crc32-table))

(defn init
  "Return the initial CRC32 state (all bits set)."
  []
  (int/u64 0xFFFFFFFF))

(defn update
  "Update a running CRC32 with additional bytes from buf.
   Returns the new CRC state.

   The algorithm: for each byte b in the input,
     crc = table[(crc XOR b) AND 0xFF] XOR (crc >> 8)
   This processes one byte per iteration using the lookup table."
  [crc buf &opt start end]
  (default start 0)
  (default end (length buf))
  (var c crc)
  (for i start end
    (def b (int/u64 (get buf i)))
    (def index (int/to-number (band (bxor c b) (int/u64 0xFF))))
    (set c (bxor (get crc32-table index) (brshift c 8))))
  c)

(defn finish
  "Finalize a CRC32 value by inverting all bits.
   Call this after all bytes have been processed."
  [crc]
  (band (bxor crc (int/u64 0xFFFFFFFF)) (int/u64 0xFFFFFFFF)))

(defn crc32
  "Compute the CRC32 of a buffer in one call."
  [buf]
  (finish (update (init) buf)))

# --- bzip2 variant: non-reflected CRC32 (MSB-first, polynomial 0x04C11DB7) ---

(def- bz2-polynomial (int/u64 0x04C11DB7))

(defn- make-bz2-crc32-table []
  (def tbl (array/new 256))
  (for i 0 256
    (var crc (blshift (int/u64 i) 24))
    (for _ 0 8
      (if (not= (int/u64 0) (band crc (int/u64 0x80000000)))
        (set crc (bxor (band (blshift crc 1) (int/u64 0xFFFFFFFF)) bz2-polynomial))
        (set crc (band (blshift crc 1) (int/u64 0xFFFFFFFF)))))
    (array/push tbl crc))
  tbl)

(def bz2-crc32-table (make-bz2-crc32-table))

(defn bz2-init [] (int/u64 0xFFFFFFFF))

(defn bz2-update [crc buf &opt start end]
  (default start 0)
  (default end (length buf))
  (var c crc)
  (for i start end
    (def b (int/u64 (get buf i)))
    (def index (int/to-number (band (brshift (bxor c (blshift b 24)) 24) (int/u64 0xFF))))
    (set c (bxor (band (blshift c 8) (int/u64 0xFFFFFFFF)) (get bz2-crc32-table index))))
  c)

(defn bz2-finish [crc]
  (band (bxor crc (int/u64 0xFFFFFFFF)) (int/u64 0xFFFFFFFF)))

(defn bz2-crc32
  "Compute the bzip2-variant CRC32 (non-reflected, MSB-first)."
  [buf]
  (bz2-finish (bz2-update (bz2-init) buf)))
