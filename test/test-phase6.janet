(import ../marble/tar)
(import ../marble/pipeline)
(import ../marble/gzip)
(import ../marble/bzip2)

(print "--- tar tests ---")

# Basic tar create/extract
(let [entries @[{:name "hello.txt" :data @"Hello, World!"}
                {:name "numbers.txt" :data @"12345"}]
      archive (tar/create entries)
      extracted (tar/extract archive)]
  (assert (= (length extracted) 2) "should extract 2 files")
  (assert (= (string ((get extracted 0) :data)) "Hello, World!") "file 1 content")
  (assert (= ((get extracted 0) :name) "hello.txt") "file 1 name")
  (assert (= (string ((get extracted 1) :data)) "12345") "file 2 content")
  (print "  tar create/extract: OK"))

# Empty archive
(let [archive (tar/create @[])
      extracted (tar/extract archive)]
  (assert (= (length extracted) 0) "empty archive")
  (print "  tar empty: OK"))

# Single file
(let [data (buffer/new-filled 1000 (chr "X"))
      entries @[{:name "big.bin" :data data}]
      archive (tar/create entries)
      extracted (tar/extract archive)]
  (assert (= (length extracted) 1) "single file count")
  (assert (= (length ((get extracted 0) :data)) 1000) "single file size")
  (print "  tar single file: OK"))

(print "--- pipeline tests ---")

# tar + gzip pipeline
(let [entries @[{:name "test.txt" :data @"Hello from pipeline!"}]
      compressed (pipeline/compress [:tar :gzip] entries)
      decompressed (pipeline/decompress [:tar :gzip] compressed)]
  (assert (= (length decompressed) 1) "pipeline should extract 1 file")
  (assert (= (string ((get decompressed 0) :data)) "Hello from pipeline!")
          "pipeline content mismatch")
  (print "  tar+gzip pipeline: OK"))

# tar + bzip2 pipeline
(let [entries @[{:name "a.txt" :data @"aaaa"}
                {:name "b.txt" :data @"bbbb"}]
      compressed (pipeline/compress [:tar :bzip2] entries)
      decompressed (pipeline/decompress [:tar :bzip2] compressed)]
  (assert (= (length decompressed) 2) "pipeline should extract 2 files")
  (assert (= (string ((get decompressed 0) :data)) "aaaa") "file a content")
  (assert (= (string ((get decompressed 1) :data)) "bbbb") "file b content")
  (print "  tar+bzip2 pipeline: OK"))

# gzip-only pipeline (no tar)
(let [data @"Just compress this"
      compressed (pipeline/compress [:gzip] data)
      decompressed (pipeline/decompress [:gzip] compressed)]
  (assert (= (string decompressed) "Just compress this") "gzip-only pipeline")
  (print "  gzip-only pipeline: OK"))

(print "--- top-level API tests ---")

(import ../marble/init :as marble)

(let [data @"Top level API test data with some repetition, repetition, repetition"
      gz (marble/compress :gzip data)
      restored (marble/decompress :gzip gz)]
  (assert (= (string restored) (string data)) "top-level gzip round-trip")
  (print "  marble/compress+decompress :gzip: OK"))

(let [data @"Top level bzip2 test"
      bz (marble/compress :bzip2 data)
      restored (marble/decompress :bzip2 bz)]
  (assert (= (string restored) (string data)) "top-level bzip2 round-trip")
  (print "  marble/compress+decompress :bzip2: OK"))

(print "--- all phase 6 tests passed ---")
