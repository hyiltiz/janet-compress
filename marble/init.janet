# marble — Pure Janet Compression Library
#
# A composable compression library supporting tar, gzip, bzip2, xz, zstd,
# ZIP archives, and PNG images. All algorithms implemented from scratch
# in pure Janet with no C code or external dependencies.

(import ./gzip)
(import ./bzip2)
(import ./xz)
(import ./zstd)
(import ./zip)
(import ./png)
(import ./tar)
(import ./pipeline)

(defn compress
  "Compress data using the specified format.
   format is one of: :gzip :bzip2 :xz :zstd
   Returns the compressed buffer."
  [format data &opt opts]
  (case format
    :gzip (gzip/compress data)
    :bzip2 (bzip2/compress data)
    :xz (xz/compress data)
    :zstd (zstd/compress data)
    (error (string "unsupported format: " format))))

(defn decompress
  "Decompress data using the specified format.
   format is one of: :gzip :bzip2 :xz :zstd
   Returns the decompressed buffer."
  [format data &opt opts]
  (case format
    :gzip (gzip/decompress data)
    :bzip2 (bzip2/decompress data)
    :xz (xz/decompress data)
    :zstd (zstd/decompress data)
    (error (string "unsupported format: " format))))

(defn tar-compress
  "Create a tar archive and compress it.
   entries: array of {:name :data} file entries.
   format: :gzip, :bzip2, :xz, :zstd"
  [entries format &opt opts]
  (pipeline/compress [:tar format] entries opts))

(defn tar-decompress
  "Decompress and extract a tar archive.
   Returns array of {:name :data} file entries."
  [format data &opt opts]
  (pipeline/decompress [:tar format] data opts))
