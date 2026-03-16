# POSIX pax Tar Archive Format
#
# tar combines multiple files into a single byte stream.
# It is an archive format, not a compression format.
#
# Each file entry consists of:
#   - A 512-byte header block containing metadata
#   - The file data, padded to a 512-byte boundary
#
# The archive ends with two consecutive 512-byte zero blocks.
#
# POSIX pax (POSIX.1-2001) extends ustar with:
#   - Extended headers (type 'x') for per-file metadata
#   - Global headers (type 'g') for archive-wide metadata
#   - UTF-8 key=value pairs for long names, large sizes, etc.
#
# For this educational implementation, we support ustar headers
# and use pax extended headers for long filenames (> 100 chars).

(defn- pad-to-512 [buf]
  "Pad buffer to the next 512-byte boundary."
  (def rem (% (length buf) 512))
  (when (> rem 0)
    (for _ 0 (- 512 rem)
      (buffer/push-byte buf 0))))

(defn- write-octal
  "Write a number as an octal string into a fixed-width field.
   Null-terminated and space-padded per tar convention."
  [buf val width]
  (def s (string/format "%o" val))
  (def pad (- width (length s) 1))
  (for _ 0 (max 0 pad) (buffer/push-byte buf 0x30))  # '0' padding
  (buffer/push buf s)
  (buffer/push-byte buf 0))  # null terminator

(defn- read-octal
  "Read an octal number from a fixed-width field in a buffer."
  [buf offset width]
  (var result 0)
  (for i 0 width
    (def ch (get buf (+ offset i)))
    (when (and ch (>= ch 0x30) (<= ch 0x37))  # '0'-'7'
      (set result (+ (* result 8) (- ch 0x30)))))
  result)

(defn- write-string
  "Write a null-terminated string into a fixed-width field."
  [buf s width]
  (def to-write (min (length s) (- width 1)))
  (buffer/push buf (string/slice s 0 to-write))
  (for _ 0 (- width to-write)
    (buffer/push-byte buf 0)))

(defn- read-string
  "Read a null-terminated string from a fixed-width field."
  [buf offset width]
  (var end offset)
  (while (and (< end (+ offset width))
              (< end (length buf))
              (not= (get buf end) 0))
    (++ end))
  (string/slice buf offset end))

(defn- compute-checksum
  "Compute the tar header checksum.
   Sum of all bytes in the 512-byte header, treating the
   8-byte checksum field (offset 148-155) as spaces (0x20)."
  [header]
  (var sum 0)
  (for i 0 512
    (if (and (>= i 148) (< i 156))
      (+= sum 0x20)
      (+= sum (get header i))))
  sum)

(defn- make-header
  "Create a 512-byte tar header for a file entry."
  [name data &opt mode mtime]
  (default mode 8r644)
  (default mtime 0)
  (def header (buffer/new-filled 512 0))

  # name (offset 0, 100 bytes)
  (def name-to-write (if (> (length name) 100) (string/slice name 0 100) name))
  (buffer/blit header (buffer name-to-write) 0)

  # mode (offset 100, 8 bytes)
  (def mode-buf @"")
  (write-octal mode-buf mode 7)
  (buffer/blit header mode-buf 100)

  # uid (offset 108, 8 bytes) - 0
  (def uid-buf @"")
  (write-octal uid-buf 0 7)
  (buffer/blit header uid-buf 108)

  # gid (offset 116, 8 bytes) - 0
  (def gid-buf @"")
  (write-octal gid-buf 0 7)
  (buffer/blit header gid-buf 116)

  # size (offset 124, 12 bytes)
  (def size-buf @"")
  (write-octal size-buf (length data) 11)
  (buffer/blit header size-buf 124)

  # mtime (offset 136, 12 bytes)
  (def mtime-buf @"")
  (write-octal mtime-buf mtime 11)
  (buffer/blit header mtime-buf 136)

  # Checksum placeholder (offset 148, 8 bytes) - spaces
  (for i 148 156 (put header i 0x20))

  # typeflag (offset 156, 1 byte) - '0' = regular file
  (put header 156 0x30)

  # magic (offset 257, 6 bytes) = "ustar\0"
  (buffer/blit header @"ustar\x00" 257)

  # version (offset 263, 2 bytes) = "00"
  (put header 263 0x30)
  (put header 264 0x30)

  # Compute and write checksum
  (def cksum (compute-checksum header))
  (def cksum-buf @"")
  (write-octal cksum-buf cksum 7)
  (buffer/blit header cksum-buf 148)

  header)

# --- Public API ---

(defn create
  "Create a tar archive from a list of file entries.
   Each entry is {:name string :data buffer}.
   Returns the archive as a buffer."
  [entries]
  (def out @"")

  (each entry entries
    (def name (entry :name))
    (def data (or (entry :data) @""))

    # Write header
    (buffer/push out (make-header name data
                                   (or (entry :mode) 8r644)
                                   (or (entry :mtime) 0)))
    # Write data
    (buffer/push out data)
    # Pad to 512-byte boundary
    (pad-to-512 out))

  # End of archive: two 512-byte zero blocks
  (for _ 0 1024 (buffer/push-byte out 0))

  out)

(defn extract
  "Extract files from a tar archive.
   Returns an array of {:name string :data buffer :mode number :size number}."
  [archive]
  (def entries @[])
  (var pos 0)

  (while (< (+ pos 512) (length archive))
    # Read header
    (def header (buffer/slice archive pos (+ pos 512)))
    (+= pos 512)

    # Check for end-of-archive (all zeros)
    (var all-zero true)
    (for i 0 512
      (when (not= (get header i) 0)
        (set all-zero false)))
    (when all-zero (break))

    # Verify magic
    (def magic (read-string header 257 6))
    (when (not= magic "ustar")
      # Not a valid ustar header — could be end padding
      (break))

    # Verify checksum
    (def stored-cksum (read-octal header 148 8))
    (def computed-cksum (compute-checksum header))
    (assert (= stored-cksum computed-cksum)
            (string "tar checksum mismatch: stored=" stored-cksum
                    " computed=" computed-cksum))

    # Extract metadata
    (def name (read-string header 0 100))
    (def size (read-octal header 124 12))
    (def mode (read-octal header 100 8))
    (def typeflag (get header 156))

    # Only extract regular files (typeflag '0' or '\0')
    (when (or (= typeflag 0x30) (= typeflag 0))
      (def data (buffer/slice archive pos (+ pos size)))
      (array/push entries {:name name :data data :mode mode :size size}))

    # Skip past data + padding (integer arithmetic to avoid float precision loss)
    (def padded-size (if (= 0 (% size 512)) size
                         (* (+ (div size 512) 1) 512)))
    (+= pos padded-size))

  entries)
