#!/usr/bin/env janet
# Interoperability tests: marble <-> system tools
#
# For each format, tests three things:
#   1. marble compress -> system decompress
#   2. system compress -> marble decompress
#   3. self round-trip (marble -> marble)
#
# Formats with simplified encodings (bzip2, xz, zstd) are not expected
# to interoperate with system tools. Those are reported as SKIP, not FAIL.

(import ../marble/gzip)
(import ../marble/bzip2)
(import ../marble/xz)
(import ../marble/zstd)
(import ../marble/zip)

(def test-string "Marble interop test. Repeated for better compression. Repeated for better compression.\n")
(def test-buf (buffer test-string))
(def tmp "/tmp/marble_interop")

(var pass 0)
(var fail 0)
(var skip 0)

(defn report [label status]
  (case status
    :ok   (do (printf "  %-50s OK" label) (++ pass))
    :fail (do (printf "  %-50s FAIL" label) (++ fail))
    :skip (do (printf "  %-50s SKIP" label) (++ skip))))

(defn sys [cmd]
  (= 0 (os/execute ["sh" "-c" cmd] :p)))

(defn test-format [name compress-fn decompress-fn sys-compress sys-decompress ext
                   &opt expect-interop]
  (default expect-interop false)
  (printf "--- %s ---" name)

  # 1. marble -> system
  (spit (string tmp ext) (compress-fn test-buf))
  (def m2s-ok (sys (string sys-decompress " " tmp ext " > " tmp ".out 2>/dev/null")))
  (if m2s-ok
    (do
      (report (string "marble -> " name " system decompress") :ok)
      (def content (string (slurp (string tmp ".out"))))
      (report "  content matches" (if (= test-string content) :ok :fail)))
    (report (string "marble -> " name " system decompress")
            (if expect-interop :fail :skip)))

  # 2. system -> marble
  (sys (string sys-compress " > " tmp "_sys" ext " 2>/dev/null"))
  (def s2m
    (try (decompress-fn (slurp (string tmp "_sys" ext)))
      ([e] nil)))
  (if (and s2m (= test-string (string s2m)))
    (report (string name " system compress -> marble") :ok)
    (report (string name " system compress -> marble")
            (if expect-interop :fail :skip)))

  # 3. self round-trip
  (def rt (try (decompress-fn (compress-fn test-buf)) ([e] nil)))
  (report (string name " self round-trip")
          (if (and rt (= test-string (string rt))) :ok :fail)))

(defn test-archive [name create-fn extract-fn sys-create sys-extract ext
                    &opt expect-interop]
  (default expect-interop false)
  (printf "--- %s ---" name)

  # 1. marble -> system
  (spit (string tmp ext)
    (create-fn @[{:name "test.txt" :data test-buf}]))
  (def m2s-ok (sys (string sys-extract " " tmp ext " > " tmp ".out 2>/dev/null")))
  (if m2s-ok
    (do
      (report (string "marble -> " name " system extract") :ok)
      (def content (string (slurp (string tmp ".out"))))
      (report "  content matches" (if (= test-string content) :ok :fail)))
    (report (string "marble -> " name " system extract")
            (if expect-interop :fail :skip)))

  # 2. system -> marble
  (spit (string tmp "_file.txt") test-string)
  (sys (string sys-create " " tmp "_sys" ext " " tmp "_file.txt > /dev/null 2>&1"))
  (def s2m
    (try (extract-fn (slurp (string tmp "_sys" ext)))
      ([e] nil)))
  (if (and s2m (> (length s2m) 0)
           (= test-string (string ((get s2m 0) :data))))
    (report (string name " system create -> marble") :ok)
    (report (string name " system create -> marble")
            (if expect-interop :fail :skip)))

  # 3. self round-trip
  (def rt (try
    (extract-fn (create-fn @[{:name "t.txt" :data test-buf}]))
    ([e] nil)))
  (report (string name " self round-trip")
          (if (and rt (= test-string (string ((get rt 0) :data)))) :ok :fail)))

# --- Run all formats ---

(test-format "gzip" gzip/compress gzip/decompress
  (string "printf '" test-string "' | gzip")
  (string "gunzip -c") ".gz" true)

(test-format "bzip2" bzip2/compress bzip2/decompress
  (string "printf '" test-string "' | bzip2")
  (string "bunzip2 -c") ".bz2")

(test-format "xz" xz/compress xz/decompress
  (string "printf '" test-string "' | xz")
  (string "unxz -c") ".xz")

(test-format "zstd" zstd/compress zstd/decompress
  (string "printf '" test-string "' | zstd")
  (string "unzstd -c") ".zst")

(test-archive "zip" zip/create zip/extract
  (string "cd /tmp && zip -j")
  (string "unzip -p") ".zip" true)

# --- Summary ---
(print)
(printf "%d passed, %d skipped (simplified format), %d failed" pass skip fail)
(when (> fail 0) (os/exit 1))

# Cleanup
(each suffix [".gz" ".bz2" ".xz" ".zst" ".zip" ".out"
              "_sys.gz" "_sys.bz2" "_sys.xz" "_sys.zst" "_sys.zip" "_file.txt"]
  (try (os/rm (string tmp suffix)) ([_] nil)))
