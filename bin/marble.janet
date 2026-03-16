#!/usr/bin/env janet
# marble CLI — compress and decompress files
#
# Usage:
#   marble compress [-f format] [-o output] input...
#   marble decompress [-o output] input
#   marble benchmark [-s size] [-f format]

(import ../marble :as marble)
(import ../marble/gzip)
(import ../marble/bzip2)
(import ../marble/xz)
(import ../marble/zstd)
(import ../marble/tar)

(defn- detect-format
  "Detect compression format from file extension."
  [filename]
  (cond
    (string/has-suffix? ".gz" filename) :gzip
    (string/has-suffix? ".tgz" filename) :tar-gzip
    (string/has-suffix? ".bz2" filename) :bzip2
    (string/has-suffix? ".tbz2" filename) :tar-bzip2
    (string/has-suffix? ".tar" filename) :tar
    :else nil))

(defn- detect-tar-format
  "Check if format implies tar wrapping."
  [fmt]
  (case fmt
    :tar-gzip :gzip
    :tar-bzip2 :bzip2
    nil))

(defn cmd-compress [args]
  (var format nil)
  (var output nil)
  (def inputs @[])
  (var i 0)
  (while (< i (length args))
    (def arg (get args i))
    (cond
      (= arg "-f") (do (++ i) (set format (keyword (get args i))))
      (= arg "-o") (do (++ i) (set output (get args i)))
      (array/push inputs arg))
    (++ i))

  (when (= (length inputs) 0)
    (eprint "error: no input files")
    (os/exit 1))

  # Default format from output extension
  (when (and (nil? format) output)
    (set format (detect-format output)))
  (default format :gzip)

  # Read input
  (def data
    (if (= (length inputs) 1)
      (slurp (get inputs 0))
      (do
        # Multiple inputs = tar them first
        (def entries @[])
        (each f inputs
          (array/push entries {:name f :data (slurp f)}))
        (tar/create entries))))

  (def compressed (marble/compress format data))

  (if output
    (do (spit output compressed)
        (printf "compressed %d -> %d bytes (%s)" (length data) (length compressed) output))
    (file/write stdout compressed)))

(defn cmd-decompress [args]
  (var output nil)
  (var input nil)
  (var i 0)
  (while (< i (length args))
    (def arg (get args i))
    (cond
      (= arg "-o") (do (++ i) (set output (get args i)))
      (set input arg))
    (++ i))

  (when (nil? input)
    (eprint "error: no input file")
    (os/exit 1))

  (def format (or (detect-format input) :gzip))
  (def data (slurp input))
  (def decompressed (marble/decompress format data))

  (if output
    (do (spit output decompressed)
        (printf "decompressed %d -> %d bytes" (length data) (length decompressed)))
    (file/write stdout decompressed)))

(defn cmd-benchmark [args]
  (var size 10000)
  (var formats [:gzip :bzip2 :xz :zstd])
  (var i 0)
  (while (< i (length args))
    (def arg (get args i))
    (cond
      (= arg "-s") (do (++ i) (set size (scan-number (get args i))))
      (= arg "-f") (do (++ i) (set formats [(keyword (get args i))])))
    (++ i))

  # Load test data: concatenation of this project's own source files.
  # Falls back to synthetic text if source files aren't found.
  (def test-data @"")
  (def source-globs ["marble/*.janet" "marble/checksum/*.janet"])
  (each glob-pat source-globs
    (try
      (each f (sorted (os/dir (string/slice glob-pat 0
                        (string/find "/*" glob-pat))))
        (when (string/has-suffix? ".janet" f)
          (def dir (string/slice glob-pat 0 (string/find "/*" glob-pat)))
          (buffer/push test-data (slurp (string dir "/" f)))))
      ([_] nil)))

  # If source files not found (e.g. running from different directory), use synthetic
  (when (= (length test-data) 0)
    (def phrases ["The quick brown fox jumps over the lazy dog. "
                  "Pack my box with five dozen liquor jugs. "
                  "How vexingly quick daft zebras jump. "])
    (while (< (length test-data) size)
      (buffer/push test-data (get phrases (% (length test-data) (length phrases))))))

  # Truncate or repeat to match requested size
  (if (> (length test-data) size)
    (buffer/popn test-data (- (length test-data) size))
    (when (< (length test-data) size)
      (def original (buffer/slice test-data))
      (while (< (length test-data) size)
        (buffer/push test-data original))
      (buffer/popn test-data (- (length test-data) size))))

  (printf "Benchmark: %d bytes of source code" size)
  (printf "%-10s %8s %8s %6s %10s %10s %s"
          "Format" "CompSize" "Ratio" "Level" "CompTime" "DecTime" "Status")
  (printf "%-10s %8s %8s %6s %10s %10s %s"
          "----------" "--------" "--------" "------" "----------" "----------" "------")

  (each fmt formats
    (try
      (do
        (def t0 (os/clock))
        (def compressed (marble/compress fmt test-data))
        (def t1 (os/clock))
        (def decompressed (marble/decompress fmt compressed))
        (def t2 (os/clock))

        (def ok (= (string decompressed) (string test-data)))

        (def ratio (string/format "%.1f%%" (* 100 (/ (length compressed) (length test-data)))))
        (def comp-ms (string/format "%.1f ms" (* 1000 (- t1 t0))))
        (def dec-ms (string/format "%.1f ms" (* 1000 (- t2 t1))))

        (printf "%-10s %8d %8s %6s %10s %10s %s"
                (string fmt) (length compressed) ratio "def" comp-ms dec-ms
                (if ok "OK" "MISMATCH")))
      ([err] (printf "%-10s (error: %s)" (string fmt) err))))

  # Compare with system tools if available
  (print)
  (print "System tool comparison:")
  (spit "/tmp/marble_bench_data" test-data)

  (each [fmt cmd-c cmd-d ext]
    [[:gzip "gzip -c" "gunzip -c" ".gz"]
     [:bzip2 "bzip2 -c" "bunzip2 -c" ".bz2"]
     [:xz "xz -c" "xz -dc" ".xz"]
     [:zstd "zstd -c" "zstd -dc" ".zst"]]
    (try
      (do
        (def t0 (os/clock))
        (os/execute ["sh" "-c" (string cmd-c " /tmp/marble_bench_data > /tmp/marble_bench_data" ext)] :p)
        (def t1 (os/clock))
        (def sys-size (get (os/stat (string "/tmp/marble_bench_data" ext)) :size))
        (os/execute ["sh" "-c" (string cmd-d " /tmp/marble_bench_data" ext " > /dev/null")] :p)
        (def t2 (os/clock))
        (def ratio (string/format "%.1f%%" (* 100 (/ sys-size (length test-data)))))
        (printf "%-10s %8d %8s %6s %10s %10s"
                (string "sys-" fmt) sys-size ratio "def"
                (string/format "%.1f ms" (* 1000 (- t1 t0)))
                (string/format "%.1f ms" (* 1000 (- t2 t1)))))
      ([err] (printf "%-10s (not available)" (string "sys-" fmt)))))

  (os/execute ["rm" "-f" "/tmp/marble_bench_data"
               "/tmp/marble_bench_data.gz"
               "/tmp/marble_bench_data.bz2"
               "/tmp/marble_bench_data.xz"
               "/tmp/marble_bench_data.zst"] :p))

# --- Main ---
(def args (dyn *args*))
(when (or (nil? args) (< (length args) 2))
  (print "marble — pure Janet compression library")
  (print)
  (print "Usage:")
  (print "  marble compress [-f format] [-o output] input...")
  (print "  marble decompress [-o output] input")
  (print "  marble benchmark [-s size] [-f format]")
  (print)
  (print "Formats: gzip, bzip2, xz, zstd")
  (os/exit 0))

(def cmd (get args 1))
(def cmd-args (array/slice args 2))

(case cmd
  "compress" (cmd-compress cmd-args)
  "decompress" (cmd-decompress cmd-args)
  "benchmark" (cmd-benchmark cmd-args)
  "bench" (cmd-benchmark cmd-args)
  (do (eprintf "unknown command: %s" cmd)
      (os/exit 1)))
