# Security tests for marble compression library
#
# Verifies that the library handles malformed and crafted inputs
# safely: no infinite loops, no crashes, bounded memory usage.
# Each test expects either a correct error or a graceful failure.

(import ../marble/gzip)
(import ../marble/bzip2)
(import ../marble/xz)
(import ../marble/zstd)
(import ../marble/zip)
(import ../marble/deflate)
(import ../marble/tar)
(import ../marble/lzma)

# Helper: assert that calling f raises an error (does not return normally)
(defn- expect-error [label f]
  (var caught false)
  (try
    (do (f) nil)
    ([err]
      (set caught true)))
  (assert caught (string label ": expected error but none was raised"))
  true)

(print "=== security tests ===")

# ---------------------------------------------------------------
# 1. Truncated gzip at various offsets
# ---------------------------------------------------------------
(print "--- truncated gzip ---")

(def valid-gzip (gzip/compress @"test data for truncation"))

(each offset [0 5 10 15]
  (when (< offset (length valid-gzip))
    (def truncated (buffer/slice valid-gzip 0 offset))
    (expect-error (string "gzip truncated at " offset)
                  (fn [] (gzip/decompress truncated))))
  (print (string "  gzip truncated at offset " offset ": OK")))

# ---------------------------------------------------------------
# 2. Truncated bzip2 header
# ---------------------------------------------------------------
(print "--- truncated bzip2 ---")

(def valid-bzip2 (bzip2/compress @"bzip2 truncation test data"))

(each offset [0 3 5 10]
  (when (< offset (length valid-bzip2))
    (def truncated (buffer/slice valid-bzip2 0 offset))
    (expect-error (string "bzip2 truncated at " offset)
                  (fn [] (bzip2/decompress truncated))))
  (print (string "  bzip2 truncated at offset " offset ": OK")))

# ---------------------------------------------------------------
# 3. Truncated xz header
# ---------------------------------------------------------------
(print "--- truncated xz ---")

(def valid-xz (xz/compress @"xz truncation test data"))

(each offset [0 6 12 15]
  (when (< offset (length valid-xz))
    (def truncated (buffer/slice valid-xz 0 offset))
    (expect-error (string "xz truncated at " offset)
                  (fn [] (xz/decompress truncated))))
  (print (string "  xz truncated at offset " offset ": OK")))

# ---------------------------------------------------------------
# 4. Truncated zstd
# ---------------------------------------------------------------
(print "--- truncated zstd ---")

(def valid-zstd (zstd/compress @"zstd truncation test data"))

(each offset [0 2 4 7]
  (when (< offset (length valid-zstd))
    (def truncated (buffer/slice valid-zstd 0 offset))
    (expect-error (string "zstd truncated at " offset)
                  (fn [] (zstd/decompress truncated))))
  (print (string "  zstd truncated at offset " offset ": OK")))

# ---------------------------------------------------------------
# 5. gzip with corrupted CRC
# ---------------------------------------------------------------
(print "--- gzip corrupted CRC ---")

(let [data @"CRC corruption test"
      compressed (gzip/compress data)
      # Corrupt the CRC (last 8 bytes: 4 CRC + 4 size; flip a bit in CRC)
      corrupt (buffer/slice compressed 0)
      crc-offset (- (length corrupt) 8)]
  (put corrupt crc-offset (bxor (get corrupt crc-offset) 0x01))
  (expect-error "gzip corrupted CRC"
                (fn [] (gzip/decompress corrupt)))
  (print "  gzip corrupted CRC: OK"))

# ---------------------------------------------------------------
# 6. gzip with wrong magic number
# ---------------------------------------------------------------
(print "--- gzip wrong magic ---")

(let [compressed (gzip/compress @"magic test")
      corrupt (buffer/slice compressed 0)]
  (put corrupt 0 0x00)
  (expect-error "gzip wrong magic"
                (fn [] (gzip/decompress corrupt)))
  (print "  gzip wrong magic: OK"))

# ---------------------------------------------------------------
# 7. gzip with FNAME flag but no null terminator
# ---------------------------------------------------------------
(print "--- gzip FNAME without null terminator ---")

(let [# Construct a gzip header with FNAME flag (0x08) set
      # but the remaining data is too short / has no null byte
      crafted @""]
  (buffer/push-byte crafted 0x1F)  # magic 1
  (buffer/push-byte crafted 0x8B)  # magic 2
  (buffer/push-byte crafted 0x08)  # method = deflate
  (buffer/push-byte crafted 0x08)  # flags = FNAME
  # mtime
  (for _ 0 4 (buffer/push-byte crafted 0x00))
  (buffer/push-byte crafted 0x00)  # xfl
  (buffer/push-byte crafted 0xFF)  # os
  # FNAME field with no null terminator, then file just ends
  (buffer/push crafted @"filename_no_null")
  (expect-error "gzip FNAME no null terminator"
                (fn [] (gzip/decompress crafted)))
  (print "  gzip FNAME without null terminator: OK"))

# ---------------------------------------------------------------
# 8. zstd with wrong magic number
# ---------------------------------------------------------------
(print "--- zstd wrong magic ---")

(let [compressed (zstd/compress @"magic test zstd")
      corrupt (buffer/slice compressed 0)]
  (put corrupt 0 0xFF)
  (expect-error "zstd wrong magic"
                (fn [] (zstd/decompress corrupt)))
  (print "  zstd wrong magic: OK"))

# ---------------------------------------------------------------
# 9. zstd with corrupted content checksum
# ---------------------------------------------------------------
(print "--- zstd corrupted checksum ---")

(let [data @"checksum corruption test for zstd"
      compressed (zstd/compress data)
      corrupt (buffer/slice compressed 0)
      # Checksum is the last 4 bytes
      ck-offset (- (length corrupt) 4)]
  (put corrupt ck-offset (bxor (get corrupt ck-offset) 0xFF))
  (expect-error "zstd corrupted checksum"
                (fn [] (zstd/decompress corrupt)))
  (print "  zstd corrupted checksum: OK"))

# ---------------------------------------------------------------
# 10. xz with corrupted stream header CRC
# ---------------------------------------------------------------
(print "--- xz corrupted stream header CRC ---")

(let [compressed (xz/compress @"xz header CRC test")
      corrupt (buffer/slice compressed 0)]
  # CRC32 of stream flags is at bytes 8-11
  (put corrupt 8 (bxor (get corrupt 8) 0x01))
  (expect-error "xz corrupted stream header CRC"
                (fn [] (xz/decompress corrupt)))
  (print "  xz corrupted stream header CRC: OK"))

# ---------------------------------------------------------------
# 11. xz with bad magic
# ---------------------------------------------------------------
(print "--- xz wrong magic ---")

(let [compressed (xz/compress @"xz magic test")
      corrupt (buffer/slice compressed 0)]
  (put corrupt 0 0x00)
  (expect-error "xz wrong magic"
                (fn [] (xz/decompress corrupt)))
  (print "  xz wrong magic: OK"))

# ---------------------------------------------------------------
# 12. ZIP with corrupted file CRC
# ---------------------------------------------------------------
(print "--- ZIP corrupted CRC ---")

(let [archive (zip/create @[{:name "test.txt" :data @"hello zip CRC"}])
      corrupt (buffer/slice archive 0)]
  # CRC-32 in local file header is at offset 14 (4 bytes)
  (put corrupt 14 (bxor (get corrupt 14) 0x01))
  (expect-error "ZIP corrupted CRC"
                (fn [] (zip/extract corrupt)))
  (print "  ZIP corrupted CRC: OK"))

# ---------------------------------------------------------------
# 13. LZMA with orig-size > 256MB (should reject)
# ---------------------------------------------------------------
(print "--- LZMA oversized claim ---")

(let [crafted @""]
  # Write a u32le value > 256MB as the size header
  # 268435457 = 0x10000001 (just over 256MB)
  (buffer/push-byte crafted 0x01)
  (buffer/push-byte crafted 0x00)
  (buffer/push-byte crafted 0x00)
  (buffer/push-byte crafted 0x10)
  # Some junk for the body
  (for _ 0 100 (buffer/push-byte crafted 0x00))
  (expect-error "LZMA size > 256MB"
                (fn [] (lzma/decompress crafted)))
  (print "  LZMA orig-size > 256MB rejected: OK"))

# ---------------------------------------------------------------
# 14. tar with corrupt checksum
# ---------------------------------------------------------------
(print "--- tar corrupt checksum ---")

(let [archive (tar/create @[{:name "test.txt" :data @"tar checksum test"}])
      corrupt (buffer/slice archive 0)]
  # Corrupt byte 0 of the header (part of filename, affects checksum)
  # but leave the checksum field at offset 148 unchanged
  (put corrupt 0 (bxor (get corrupt 0) 0xFF))
  (expect-error "tar corrupt checksum"
                (fn [] (tar/extract corrupt)))
  (print "  tar corrupt checksum: OK"))

# ---------------------------------------------------------------
# 15. Completely empty buffers for decompression (not compress)
# ---------------------------------------------------------------
(print "--- empty buffer decompression ---")

(expect-error "gzip decompress empty" (fn [] (gzip/decompress @"")))
(print "  gzip decompress empty: OK")

(expect-error "xz decompress empty" (fn [] (xz/decompress @"")))
(print "  xz decompress empty: OK")

(expect-error "zstd decompress empty" (fn [] (zstd/decompress @"")))
(print "  zstd decompress empty: OK")

# ---------------------------------------------------------------
# 16. Random garbage as compressed data
# ---------------------------------------------------------------
(print "--- garbage input ---")

(def garbage @"")
(var gs 42)
(for _ 0 200
  (set gs (% (+ (* gs 1103515245) 12345) 256))
  (buffer/push-byte garbage gs))

(expect-error "gzip garbage" (fn [] (gzip/decompress garbage)))
(print "  gzip garbage: OK")

(expect-error "zstd garbage" (fn [] (zstd/decompress garbage)))
(print "  zstd garbage: OK")

(expect-error "xz garbage" (fn [] (xz/decompress garbage)))
(print "  xz garbage: OK")

# ---------------------------------------------------------------
# 17. gzip with invalid compression method
# ---------------------------------------------------------------
(print "--- gzip invalid method ---")

(let [compressed (gzip/compress @"method test")
      corrupt (buffer/slice compressed 0)]
  (put corrupt 2 0x09)  # method 9 instead of 8
  (expect-error "gzip invalid method"
                (fn [] (gzip/decompress corrupt)))
  (print "  gzip invalid method: OK"))

# ---------------------------------------------------------------
# 18. xz footer magic mismatch
# ---------------------------------------------------------------
(print "--- xz footer magic mismatch ---")

(let [compressed (xz/compress @"xz footer test")
      corrupt (buffer/slice compressed 0)]
  # Last 2 bytes should be 0x59 0x5A -- corrupt them
  (put corrupt (- (length corrupt) 1) 0x00)
  (expect-error "xz footer magic mismatch"
                (fn [] (xz/decompress corrupt)))
  (print "  xz footer magic mismatch: OK"))

# ---------------------------------------------------------------
# 19. Very short valid-looking headers
# ---------------------------------------------------------------
(print "--- minimal invalid frames ---")

# gzip header too short
(expect-error "gzip 10 byte header only"
              (fn [] (gzip/decompress @"\x1F\x8B\x08\x00\x00\x00\x00\x00\x00\xFF")))
(print "  gzip header-only (10 bytes): OK")

# zstd just magic, no descriptor
(expect-error "zstd magic only"
              (fn [] (zstd/decompress @"\x28\xB5\x2F\xFD")))
(print "  zstd magic only: OK")

# ---------------------------------------------------------------
# 20. ZIP with no files (just end-of-central-directory)
# ---------------------------------------------------------------
(print "--- ZIP edge cases ---")

(let [empty-zip (zip/create @[])
      extracted (zip/extract empty-zip)]
  (assert (= (length extracted) 0) "empty ZIP should have 0 files")
  (print "  ZIP with no files: OK"))

# ---------------------------------------------------------------
# 21. LZMA with zero size
# ---------------------------------------------------------------
(print "--- LZMA zero size ---")

(let [crafted @"\x00\x00\x00\x00"
      result (lzma/decompress crafted)]
  (assert (= (length result) 0) "LZMA zero size should give empty output")
  (print "  LZMA zero size: OK"))

# ---------------------------------------------------------------
# 22. gzip with FEXTRA flag and truncation
# ---------------------------------------------------------------
(print "--- gzip FEXTRA truncated ---")

(let [crafted @""]
  (buffer/push-byte crafted 0x1F)  # magic 1
  (buffer/push-byte crafted 0x8B)  # magic 2
  (buffer/push-byte crafted 0x08)  # method
  (buffer/push-byte crafted 0x04)  # flags = FEXTRA
  (for _ 0 4 (buffer/push-byte crafted 0x00))  # mtime
  (buffer/push-byte crafted 0x00)  # xfl
  (buffer/push-byte crafted 0xFF)  # os
  # FEXTRA: xlen says 100 bytes but we only provide 2
  (buffer/push-byte crafted 0x64)  # xlen low = 100
  (buffer/push-byte crafted 0x00)  # xlen high = 0
  (buffer/push-byte crafted 0xAA)
  (buffer/push-byte crafted 0xBB)
  # Truncated -- not enough FEXTRA data, and no DEFLATE or trailer
  (expect-error "gzip FEXTRA truncated"
                (fn [] (gzip/decompress crafted)))
  (print "  gzip FEXTRA truncated: OK"))

# ---------------------------------------------------------------
# 23. gzip size mismatch in trailer
# ---------------------------------------------------------------
(print "--- gzip trailer size mismatch ---")

(let [data @"size mismatch test"
      compressed (gzip/compress data)
      corrupt (buffer/slice compressed 0)
      # Size field is last 4 bytes; set it to wrong value
      sz-offset (- (length corrupt) 4)]
  (put corrupt sz-offset 0xFF)
  (put corrupt (+ sz-offset 1) 0xFF)
  (put corrupt (+ sz-offset 2) 0x00)
  (put corrupt (+ sz-offset 3) 0x00)
  (expect-error "gzip size mismatch"
                (fn [] (gzip/decompress corrupt)))
  (print "  gzip trailer size mismatch: OK"))

(print "=== all security tests passed ===")
