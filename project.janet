(declare-project
  :name "marble"
  :description "Pure Janet compression library (gzip, bzip2, xz, zstd, ZIP, PNG, tar)"
  :version "0.1.0"
  :author "hyiltiz"
  :license "MIT"
  :url "https://github.com/hyiltiz/janet-compress"
  :dependencies [])

(declare-source
  :source ["marble"])

(declare-executable
  :name "marble"
  :entry "bin/marble.janet")
