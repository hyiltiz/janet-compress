# PNG Image Format
#
# PNG compresses image data using DEFLATE, but first applies row-level
# predictive filters that exploit spatial correlation between pixels.
#
# The key educational insight: filtering is a domain-specific preprocessing
# step that makes the data more compressible without changing the compression
# algorithm. A row of slowly-changing pixel values [100, 101, 102, 103]
# becomes [100, 1, 1, 1] after the Sub filter — much easier for LZ77.
#
# PNG filter types (applied independently to each row):
#   0 None:    raw bytes
#   1 Sub:     difference from the pixel to the left
#   2 Up:      difference from the pixel above
#   3 Average: difference from the average of left and above
#   4 Paeth:   difference from the Paeth predictor (left, above, upper-left)
#
# PNG file structure:
#   8-byte signature
#   IHDR chunk: width, height, bit depth, color type
#   IDAT chunk(s): DEFLATE-compressed filtered image data
#   IEND chunk: empty, marks end of file
#
# Each chunk: [4-byte length] [4-byte type] [data] [4-byte CRC32 of type+data]

(import ./deflate)
(import ./checksum/crc32)

(def- png-signature @"\x89PNG\r\n\x1A\n")

(defn- write-u32be [buf val]
  "Write a 32-bit big-endian value."
  (def v (math/floor val))
  (buffer/push-byte buf (% (math/floor (/ v 16777216)) 256))
  (buffer/push-byte buf (% (math/floor (/ v 65536)) 256))
  (buffer/push-byte buf (% (math/floor (/ v 256)) 256))
  (buffer/push-byte buf (% v 256)))

(defn- read-u32be [buf pos]
  (+ (* (get buf pos) 16777216)
     (* (get buf (+ pos 1)) 65536)
     (* (get buf (+ pos 2)) 256)
     (get buf (+ pos 3))))

(defn- write-chunk [out chunk-type data]
  "Write a PNG chunk: length, type, data, CRC32."
  (write-u32be out (length data))
  (buffer/push out chunk-type)
  (buffer/push out data)
  # CRC32 covers type + data
  (def crc-input @"")
  (buffer/push crc-input chunk-type)
  (buffer/push crc-input data)
  (write-u32be out (int/to-number (crc32/crc32 crc-input))))

# --- Paeth predictor ---

(defn- paeth-predict [a b c]
  "PNG Paeth predictor: given left (a), above (b), upper-left (c),
   return whichever of a, b, c is closest to p = a + b - c."
  (def p (+ a b (- c)))
  (def pa (math/abs (- p a)))
  (def pb (math/abs (- p b)))
  (def pc (math/abs (- p c)))
  (cond
    (and (<= pa pb) (<= pa pc)) a
    (<= pb pc) b
    c))

# --- Row filters ---

(defn- filter-row [raw-row prev-row bpp filter-type]
  "Apply one PNG filter to a row. bpp = bytes per pixel."
  (def width (length raw-row))
  (def out (buffer/new width))
  (for i 0 width
    (def x (get raw-row i))
    (def a (if (>= (- i bpp) 0) (get raw-row (- i bpp)) 0))
    (def b (if prev-row (get prev-row i) 0))
    (def c (if (and prev-row (>= (- i bpp) 0)) (get prev-row (- i bpp)) 0))
    (buffer/push-byte out
      (% (- x (case filter-type
                0 0
                1 a
                2 b
                3 (math/floor (/ (+ a b) 2))
                4 (paeth-predict a b c)))
         256)))
  out)

(defn- unfilter-row [filt-row prev-row bpp filter-type]
  "Reverse a PNG filter on a row."
  (def width (length filt-row))
  (def out (buffer/new width))
  (for i 0 width
    (def x (get filt-row i))
    (def a (if (>= (- i bpp) 0) (get out (- i bpp)) 0))
    (def b (if prev-row (get prev-row i) 0))
    (def c (if (and prev-row (>= (- i bpp) 0)) (get prev-row (- i bpp)) 0))
    (buffer/push-byte out
      (% (+ x (case filter-type
                0 0
                1 a
                2 b
                3 (math/floor (/ (+ a b) 2))
                4 (paeth-predict a b c)))
         256)))
  out)

(defn- choose-filter [raw-row prev-row bpp]
  "Choose the filter that minimizes the sum of absolute values (heuristic).
   Returns [filter-type filtered-row]."
  (var best-sum 999999999)
  (var best-type 0)
  (var best-row nil)
  (for ft 0 5
    (def filtered (filter-row raw-row prev-row bpp ft))
    (var total 0)
    (each b filtered
      # Treat as signed: values > 127 are negative differences
      (+= total (if (> b 127) (- 256 b) b)))
    (when (< total best-sum)
      (set best-sum total)
      (set best-type ft)
      (set best-row filtered)))
  [best-type best-row])

# --- Public API ---

(defn encode
  "Encode raw pixel data as a PNG image.
   img is {:width :height :channels :data}
   channels: 1=grayscale, 3=RGB, 4=RGBA
   data: buffer of width*height*channels bytes, row-major."
  [img]
  (def width (img :width))
  (def height (img :height))
  (def channels (img :channels))
  (def data (img :data))
  (def bpp channels)  # bytes per pixel (assuming 8-bit depth)
  (def row-bytes (* width channels))

  (assert (= (length data) (* width height channels))
          "pixel data length mismatch")

  (def out @"")

  # PNG signature
  (buffer/push out png-signature)

  # IHDR chunk
  (def ihdr @"")
  (write-u32be ihdr width)
  (write-u32be ihdr height)
  (buffer/push-byte ihdr 8)  # bit depth = 8
  (buffer/push-byte ihdr
    (case channels
      1 0   # grayscale
      3 2   # RGB
      4 6   # RGBA
      (error (string "unsupported channel count: " channels))))
  (buffer/push-byte ihdr 0)  # compression method = deflate
  (buffer/push-byte ihdr 0)  # filter method = adaptive
  (buffer/push-byte ihdr 0)  # interlace = none
  (write-chunk out "IHDR" ihdr)

  # Filter and compress image data
  # Each row gets a filter-type byte prepended, then all rows are
  # concatenated and DEFLATE-compressed as a single stream.
  (def filtered @"")
  (var prev-row nil)
  (for y 0 height
    (def row-start (* y row-bytes))
    (def raw-row (buffer/slice data row-start (+ row-start row-bytes)))
    (def [ftype frow] (choose-filter raw-row prev-row bpp))
    (buffer/push-byte filtered ftype)
    (buffer/push filtered frow)
    (set prev-row raw-row))

  # zlib wrapper: CMF + FLG + DEFLATE data + Adler32
  # CMF = 0x78 (deflate, window size 32K), FLG = 0x01 (no dict, check bits)
  (def zlib-data @"\x78\x01")
  (buffer/push zlib-data (deflate/compress filtered))
  # Adler32 of unfiltered data (simplified: just use 1 as placeholder)
  # A proper implementation would compute Adler32 of the filtered data
  (var s1 1)
  (var s2 0)
  (each b filtered
    (set s1 (% (+ s1 b) 65521))
    (set s2 (% (+ s2 s1) 65521)))
  (def adler (+ (* s2 65536) s1))
  (write-u32be zlib-data adler)

  (write-chunk out "IDAT" zlib-data)

  # IEND chunk
  (write-chunk out "IEND" @"")

  out)

(defn decode
  "Decode a PNG image to raw pixel data.
   Returns {:width :height :channels :data}."
  [png-data]
  (assert (>= (length png-data) 8) "PNG data too short")

  # Verify signature
  (for i 0 8
    (assert (= (get png-data i) (get png-signature i))
            "not a PNG file (bad signature)"))

  (var pos 8)
  (var width 0)
  (var height 0)
  (var channels 0)
  (def idat-chunks @"")

  # Read chunks
  (while (< pos (length png-data))
    (assert (<= (+ pos 8) (length png-data)) "truncated PNG chunk header")
    (def chunk-len (read-u32be png-data pos))
    (def chunk-type (string/slice png-data (+ pos 4) (+ pos 8)))
    (def chunk-data (buffer/slice png-data (+ pos 8) (+ pos 8 chunk-len)))
    (+= pos (+ 12 chunk-len))  # 4 len + 4 type + data + 4 crc

    (case chunk-type
      "IHDR"
      (do
        (set width (read-u32be chunk-data 0))
        (set height (read-u32be chunk-data 4))
        (def bit-depth (get chunk-data 8))
        (def color-type (get chunk-data 9))
        (assert (= bit-depth 8) "only 8-bit depth supported")
        (set channels (case color-type
                        0 1   # grayscale
                        2 3   # RGB
                        6 4   # RGBA
                        (error (string "unsupported color type: " color-type)))))

      "IDAT"
      (buffer/push idat-chunks chunk-data)

      "IEND"
      (break)))

  # Strip zlib wrapper: skip 2-byte header, ignore 4-byte Adler32 trailer
  (assert (>= (length idat-chunks) 6) "IDAT too short")
  (def deflate-data (buffer/slice idat-chunks 2 (- (length idat-chunks) 4)))
  (def filtered (deflate/decompress deflate-data))

  # Unfilter rows
  (def bpp channels)
  (def row-bytes (* width channels))
  (def output (buffer/new (* width height channels)))
  (var prev-row nil)
  (var fpos 0)

  (for y 0 height
    (def filter-type (get filtered fpos))
    (++ fpos)
    (def filt-row (buffer/slice filtered fpos (+ fpos row-bytes)))
    (+= fpos row-bytes)
    (def raw-row (unfilter-row filt-row prev-row bpp filter-type))
    (buffer/push output raw-row)
    (set prev-row raw-row))

  {:width width :height height :channels channels :data output})
