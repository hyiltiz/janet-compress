(import ../marble/zip)

(print "--- zip tests ---")

# Basic round-trip
(let [entries @[{:name "hello.txt" :data @"Hello, World!"}
                {:name "numbers.txt" :data @"12345"}]
      archive (zip/create entries)
      extracted (zip/extract archive)]
  (assert (= (length extracted) 2) "should extract 2 files")
  (assert (= ((get extracted 0) :name) "hello.txt") "file 1 name")
  (assert (= (string ((get extracted 0) :data)) "Hello, World!") "file 1 data")
  (assert (= ((get extracted 1) :name) "numbers.txt") "file 2 name")
  (assert (= (string ((get extracted 1) :data)) "12345") "file 2 data")
  (print "  zip create/extract: OK"))

# Single file with repetitive data (should compress)
(let [data (buffer/new-filled 1000 (chr "A"))
      archive (zip/create @[{:name "big.txt" :data data}])
      extracted (zip/extract archive)]
  (assert (= (length extracted) 1) "single file count")
  (assert (= (string ((get extracted 0) :data)) (string data)) "single file data")
  (assert (< (length archive) (+ (length data) 200)) "should compress repeated data")
  (printf "  zip compression: %d -> %d bytes" (length data) (length archive))
  (print "  zip single compressed file: OK"))

# Empty file
(let [archive (zip/create @[{:name "empty.txt" :data @""}])
      extracted (zip/extract archive)]
  (assert (= (length extracted) 1) "empty file count")
  (assert (= (length ((get extracted 0) :data)) 0) "empty file size")
  (print "  zip empty file: OK"))

# Multiple files with mixed content
(let [entries @[{:name "a.txt" :data @"short"}
                {:name "b.bin" :data (buffer/new-filled 500 0xFF)}
                {:name "c.txt" :data @"the quick brown fox jumps over the lazy dog"}]
      archive (zip/create entries)
      extracted (zip/extract archive)]
  (assert (= (length extracted) 3) "3 files")
  (assert (= (string ((get extracted 2) :data))
             "the quick brown fox jumps over the lazy dog") "file 3 content")
  (print "  zip multiple files: OK"))

(print "--- all zip tests passed ---")
