# marble

A pure-Janet compression library implementing tar, gzip, bzip2, xz, zstd, ZIP, and PNG from scratch. No C code, no FFI, no external dependencies.

Built for learning. Every algorithm — Huffman coding, LZ77, BWT, range coding, FSE/tANS, CRC32, XXH64 — is implemented in readable Janet with explanatory comments.

## Quick start

```sh
make test          # run all test suites
make bench         # benchmark all formats (5KB)
make bench-interop # verify against system gzip/bzip2/xz/zstd/zip
```

## Formats

| Format | Compress | Decompress | System interop |
|--------|----------|------------|----------------|
| gzip   | DEFLATE (LZ77 + dynamic Huffman) | yes | bidirectional |
| bzip2  | BWT + MTF + RLE + Huffman | yes | bidirectional |
| xz     | LZMA2 uncompressed chunks | LZMA2 uncompressed | marble->system |
| zstd   | raw blocks + XXH64 checksum | raw + RLE | marble->system |
| ZIP    | DEFLATE per file | yes | bidirectional |
| PNG    | row filters + DEFLATE | yes | marble->system |
| tar    | POSIX ustar | yes | n/a (archive, not compression) |

## Library usage

```janet
(import marble)

# Compress / decompress
(def gz (marble/compress :gzip (buffer "hello")))
(def original (marble/decompress :gzip gz))

# Archive + compress pipeline
(def archive (marble/tar-compress
  [{:name "a.txt" :data (buffer "contents")}]
  :gzip))

# Individual modules
(import marble/deflate)
(import marble/huffman)
(import marble/lz)
(import marble/checksum/crc32)
```

## CLI

```sh
janet bin/marble.janet compress -f gzip -o out.gz input.txt
janet bin/marble.janet decompress -o output.txt input.gz
janet bin/marble.janet benchmark -s 50000
```

## Architecture

Shared building blocks are reused across formats:

```
                 gzip   bzip2   xz    zstd   ZIP   PNG
bitio (LSB)       x                    x      x     x
bitio (MSB)              x
huffman           x       x            x      x     x
lz77              x              x
crc32             x       x*     x            x     x
crc64                            x
xxh64                                  x
rangecoder                       x
fse/tANS                               x
bwt                      x
mtf                      x
rle                      x
```

*bzip2 uses a non-reflected CRC32 variant.

## Project structure

```
marble/
  init.janet          top-level API
  codec.janet         codec protocol (feed/drain/finish)
  pipeline.janet      composable format pipelines
  bitio.janet         bit-level I/O (LSB + MSB)
  huffman.janet       canonical Huffman coding
  lz.janet            LZ77 hash-chain match finder
  deflate.janet       DEFLATE (fixed + dynamic Huffman)
  gzip.janet          gzip framing
  bwt.janet           Burrows-Wheeler transform (radix sort)
  mtf.janet           move-to-front transform
  rle.janet           run-length encoding (bzip2 variants)
  bzip2.janet         bzip2 framing
  rangecoder.janet    range coder (arithmetic coding)
  lzma.janet          simplified LZMA codec
  xz.janet            xz framing + LZMA2
  fse.janet           Finite State Entropy (tANS)
  zstd.janet          Zstandard framing
  zip.janet           ZIP archive
  png.janet           PNG image (row filters + DEFLATE)
  tar.janet           POSIX ustar tar
  checksum/
    crc32.janet       CRC32 (reflected + bzip2 non-reflected)
    crc64.janet       CRC64 (ECMA-182)
    xxhash.janet      XXH32 + XXH64
bin/
  marble.janet        CLI
test/
  test-phase[1-6].janet    unit tests per phase
  test-bzip2.janet         bzip2 format tests
  test-zip.janet           ZIP tests
  test-png.janet           PNG tests
  test-adversarial.janet   edge cases + boundary conditions
  test-security.janet      malformed input handling
  test-dynamic-huffman.janet  dynamic Huffman verification
  interop.janet            system tool interop tests
```

## Install via jpm

```sh
jpm install  # installs to JANET_PATH
```

Or add as a dependency in your `project.janet`:

```janet
(declare-project
  :dependencies [{:url "https://github.com/marble-janet/marble.git"}])
```

Then `(import marble)` in your code.

## License

MIT
