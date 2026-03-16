# ZIP Archive Format
#
# ZIP uses DEFLATE compression with per-file framing.
# Unlike tar (sequential scan), ZIP has a central directory at the end
# that enables random access to individual files.
#
# Structure:
#   For each file:
#     Local file header (30 bytes + filename)
#     Compressed data (DEFLATE)
#   Central directory:
#     One entry per file (46 bytes + filename)
#   End of central directory record (22 bytes)
#
# This implementation supports DEFLATE (method 8) and stored (method 0).

(import ./deflate)
(import ./checksum/crc32)

(defn- write-u16le [buf val]
  (buffer/push-byte buf (% val 256))
  (buffer/push-byte buf (% (math/floor (/ val 256)) 256)))

(defn- write-u32le [buf val]
  (def v (math/floor val))
  (buffer/push-byte buf (% v 256))
  (buffer/push-byte buf (% (math/floor (/ v 256)) 256))
  (buffer/push-byte buf (% (math/floor (/ v 65536)) 256))
  (buffer/push-byte buf (% (math/floor (/ v 16777216)) 256)))

(defn- read-u16le [buf pos]
  (+ (get buf pos) (* (get buf (+ pos 1)) 256)))

(defn- read-u32le [buf pos]
  (+ (get buf pos)
     (* (get buf (+ pos 1)) 256)
     (* (get buf (+ pos 2)) 65536)
     (* (get buf (+ pos 3)) 16777216)))

(defn create
  "Create a ZIP archive from an array of {:name :data} entries.
   Returns the archive as a buffer."
  [entries]
  (def out @"")
  (def directory @[])

  (each entry entries
    (def name (or (entry :name) ""))
    (def data (or (entry :data) @""))
    (def file-crc (int/to-number (crc32/crc32 data)))
    (def compressed (deflate/compress data))

    # Use DEFLATE if it's smaller, otherwise store
    (var method 8)
    (var cdata compressed)
    (when (>= (length compressed) (length data))
      (set method 0)
      (set cdata data))

    (def local-offset (length out))

    # Local file header
    (write-u32le out 0x04034B50)        # signature
    (write-u16le out 20)                # version needed (2.0)
    (write-u16le out 0)                 # general purpose bit flag
    (write-u16le out method)            # compression method
    (write-u16le out 0)                 # last mod time
    (write-u16le out 0)                 # last mod date
    (write-u32le out file-crc)          # CRC-32
    (write-u32le out (length cdata))    # compressed size
    (write-u32le out (length data))     # uncompressed size
    (write-u16le out (length name))     # filename length
    (write-u16le out 0)                 # extra field length
    (buffer/push out name)              # filename
    (buffer/push out cdata)             # compressed data

    # Remember for central directory
    (array/push directory
      {:name name :crc file-crc :csize (length cdata)
       :usize (length data) :method method :offset local-offset}))

  # Central directory
  (def cd-offset (length out))
  (each entry directory
    (write-u32le out 0x02014B50)          # signature
    (write-u16le out 20)                  # version made by
    (write-u16le out 20)                  # version needed
    (write-u16le out 0)                   # flags
    (write-u16le out (entry :method))     # method
    (write-u16le out 0)                   # mod time
    (write-u16le out 0)                   # mod date
    (write-u32le out (entry :crc))        # CRC-32
    (write-u32le out (entry :csize))      # compressed size
    (write-u32le out (entry :usize))      # uncompressed size
    (write-u16le out (length (entry :name)))  # filename length
    (write-u16le out 0)                   # extra field length
    (write-u16le out 0)                   # comment length
    (write-u16le out 0)                   # disk number start
    (write-u16le out 0)                   # internal attrs
    (write-u32le out 0)                   # external attrs
    (write-u32le out (entry :offset))     # local header offset
    (buffer/push out (entry :name)))

  (def cd-size (- (length out) cd-offset))

  # End of central directory record
  (write-u32le out 0x06054B50)          # signature
  (write-u16le out 0)                   # disk number
  (write-u16le out 0)                   # disk with CD
  (write-u16le out (length directory))  # entries on this disk
  (write-u16le out (length directory))  # total entries
  (write-u32le out cd-size)             # CD size
  (write-u32le out cd-offset)           # CD offset
  (write-u16le out 0)                   # comment length

  out)

(defn extract
  "Extract files from a ZIP archive.
   Returns an array of {:name :data :size}."
  [archive]
  (def entries @[])
  (var pos 0)

  (while (< (+ pos 4) (length archive))
    (def sig (read-u32le archive pos))

    # Local file header
    (when (not= sig 0x04034B50) (break))

    (def method (read-u16le archive (+ pos 8)))
    (def file-crc (read-u32le archive (+ pos 14)))
    (def csize (read-u32le archive (+ pos 18)))
    (def usize (read-u32le archive (+ pos 22)))
    (def name-len (read-u16le archive (+ pos 26)))
    (def extra-len (read-u16le archive (+ pos 28)))

    (def name (string/slice archive (+ pos 30) (+ pos 30 name-len)))
    (def data-start (+ pos 30 name-len extra-len))
    (def cdata (buffer/slice archive data-start (+ data-start csize)))

    (var file-data nil)
    (cond
      (= method 0) (set file-data cdata)
      (= method 8) (set file-data (deflate/decompress cdata))
      (error (string "unsupported ZIP compression method: " method)))

    # Verify CRC
    (def actual-crc (int/to-number (crc32/crc32 file-data)))
    (assert (= actual-crc file-crc)
            (string "ZIP CRC mismatch for " name))

    (array/push entries {:name name :data file-data :size (length file-data)})
    (+= pos (+ 30 name-len extra-len csize)))

  entries)
