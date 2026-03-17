# marble

[![CI](https://github.com/hyiltiz/janet-compress/actions/workflows/ci.yml/badge.svg)](https://github.com/hyiltiz/janet-compress/actions/workflows/ci.yml)

A pure-Janet compression library implementing tar, gzip, bzip2, xz, zstd, ZIP, and PNG from scratch. No C code, no FFI, no external dependencies.

Built for learning. Every algorithm — Huffman coding, LZ77, BWT, range coding, FSE/tANS, CRC32, XXH64 — is implemented in readable Janet with explanatory comments.

## Why marble

Janet's standard library and spork have no compression or archive support. The few third-party options — janet-miniz (raw deflate), jlzf (LZF), janet-lzo (LZO) — are C binding wrappers, all low-activity or archived, and none covers gzip framing, bzip2, xz, zstd, tar, zip, or PNG. On the hashing side, jhydro and janetls provide cryptographic primitives via C libraries, but not the integrity checksums (CRC32, CRC64, XXH64) that compression formats require.

marble fills this gap as the only pure-Janet compression library. It implements seven formats end-to-end with no C code or FFI, so it works anywhere Janet runs — no native toolchain needed. The only functional overlap with an existing package is raw DEFLATE (shared with janet-miniz), but marble adds gzip/ZIP framing, dynamic Huffman, and five additional format families that have no Janet implementation elsewhere.

The primary goal is educational rather than production throughput. Each algorithm is written for readability, with comments explaining the data structures and encoding decisions. The library is suitable as a teaching reference, for environments where C dependencies are impractical, or as a starting point for format-specific tooling in pure Janet.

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
  :dependencies [{:url "https://github.com/hyiltiz/janet-compress.git"}])
```

Then `(import marble)` in your code.

## Learning guide

Recommended reading order for studying compression. Each level builds on the previous; you can stop at any level and have a coherent understanding of that tier.

```
Level 1 — Foundations:
  checksum/crc32.janet     polynomial math, lookup tables
  bitio.janet              bit-level I/O, LSB vs MSB packing
  codec.janet              the codec protocol pattern

Level 2 — First complete codec (read gzip end-to-end):
  huffman.janet            Huffman trees, canonical codes, Kraft inequality
  lz.janet                 LZ77 sliding window, hash chains
  deflate.janet            combining LZ77 + Huffman, fixed vs dynamic tables
  gzip.janet               format framing, CRC integrity

Level 3 — Alternative approaches:
  bwt.janet                BWT via prefix doubling + radix sort
  mtf.janet                move-to-front, locality exploitation
  rle.janet                run-length encoding, bijective base-2
  bzip2.janet              pipeline composition: RLE→BWT→MTF→RLE→Huffman

Level 4 — Arithmetic coding:
  rangecoder.janet         range coding, adaptive probability models
  lzma.janet               combining range coder + LZ77
  xz.janet                 LZMA2 container format

Level 5 — Modern entropy coding:
  fse.janet                tANS finite state entropy
  checksum/xxhash.janet    XXH32/XXH64 hash design
  zstd.janet               modern framing, XXH64 checksums

Level 6 — Applications:
  tar.janet                archive format design
  zip.janet                archive + per-file compression
  png.janet                predictive filtering before compression
  pipeline.janet           composing codecs
```

## Achievements

- 7 format implementations, 23 source modules, 4547 lines of Janet
- 13 test files, 2060 lines (unit, adversarial, security, interop)
- System interop: gzip, bzip2, ZIP bidirectional; xz, zstd, PNG marble->system
- Shared building blocks: one Huffman module serves gzip, bzip2, zstd, ZIP, and PNG
- Performance: gzip/bzip2 within 1-2% of system tools on compression ratio
- BWT sort: 272x speedup from naive to radix sort (evidence-based optimization)

## Next steps

High impact, low effort (reuse existing modules):

1. **JPEG baseline** (~350 LOC) — DCT + quantization + Huffman. Teaches frequency-domain compression. Reuses huffman.janet and bitio.janet. Only new concept: DCT matrix.
2. **Adler32 + zlib wrapper** (~60 LOC) — trivial checksum + DEFLATE wrapper. Enables raw DEFLATE round-trip with checksum. Used by many formats internally.
3. **LZMA2 compressed chunks** (~150 LOC) — implement LZMA1 encode/decode within LZMA2 chunk format. Would make xz actually compress and enable bidirectional system interop.
4. **zstd compressed blocks** (~200 LOC) — implement real zstd compressed block format (Huffman literals + FSE sequences). All building blocks exist. Would enable bidirectional zstd interop.

Medium effort, high educational value:

5. **Visualization tool** — Janet script showing compression pipeline step-by-step (input -> LZ77 tokens -> Huffman codes -> bitstream) for small inputs.
6. **Compression ratio analyzer** — tool reporting per-stage contribution (how much does LZ77 save vs Huffman vs framing overhead).

## License

MIT
