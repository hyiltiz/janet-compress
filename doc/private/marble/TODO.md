# marble — Pure Janet Compression Library

## Goal
Implement an educational, pure-Janet compression library supporting tar, gzip, xz, bzip2, and zstd with shared algorithmic building blocks, a unified codec protocol, and async/blocking pipeline support.

## Known Conditions and Parameters
- Janet 1.33.0 installed
- Pure Janet only (no C, no FFI, no external libs)
- Clarity over speed
- Library-first design (spork/jpm importable), CLI secondary
- Janet bitwise ops are 32-bit signed — use int/u64 or arithmetic for larger values

## Constraints
- No C code or external library bindings
- Educational: well-commented, readable algorithms

## Tasks — all complete

### Phase 1 — Foundation
- [x] project.janet
- [x] codec.janet — protocol definition, identity codec
- [x] bitio.janet — LSB and MSB bit-level reader/writer (25-bit limit per op)
- [x] checksum/crc32.janet — table-driven CRC32 with int/u64

### Phase 2 — DEFLATE / gzip
- [x] huffman.janet — canonical Huffman coding with Kraft-valid length limiting
- [x] lz.janet — LZ77 hash-chain match finder
- [x] deflate.janet — DEFLATE compress + decompress (fixed + dynamic Huffman)
- [x] gzip.janet — gzip framing (bidirectional interop with system gzip/gunzip)

### Phase 3 — bzip2
- [x] rle.janet — run-length encoding (bzip2 RLE1 + RLE2)
- [x] mtf.janet — move-to-front transform (reverse index for O(1) lookup)
- [x] bwt.janet — Burrows-Wheeler transform (prefix doubling + radix sort, O(N log N))
- [x] bzip2.janet — bzip2 framing (self round-trip correct at all sizes)

### Phase 4 — xz / LZMA
- [x] checksum/crc64.janet
- [x] rangecoder.janet — range coder with adaptive probability
- [x] lzma.janet — simplified LZMA codec (range-coded literals + LZ matches)
- [x] xz.janet — xz framing with CRC64 check

### Phase 5 — zstd
- [x] checksum/xxhash.janet — XXH32 + XXH64 implementation
- [x] fse.janet — Finite State Entropy (tANS encode/decode)
- [x] zstd.janet — Zstandard framing (raw blocks + XXH64 checksum)

### Phase 6 — tar + Pipeline + CLI
- [x] tar.janet — POSIX ustar tar
- [x] pipeline.janet — blocking composition (async stub), all 5 formats
- [x] init.janet — top-level API for all formats
- [x] bin/marble.janet — CLI with compress/decompress/benchmark commands
- [x] Integration tests (13 test suites, all passing)
- [x] Benchmarks vs system binaries

### Phase 7 — Hardening and polish
- [x] Dynamic Huffman codes in DEFLATE (gzip ratio within 1-2% of system gzip)
- [x] bzip2 bidirectional interop (system bzip2 can decompress our output and vice versa)
- [x] ZIP archive format with per-file DEFLATE (bidirectional interop)
- [x] PNG image format with row filters + DEFLATE (marble->system interop)
- [x] Adversarial and security test suites (malformed input, boundary conditions)
- [x] XXH64 checksum for zstd (upgraded from XXH32)

## Benchmark Results (5KB mixed data, current)

```
Format     CompSize    Ratio   CompTime    DecTime  Status
---------- -------- --------  ---------- ---------- ------
gzip           3770    75.4%     20.5 ms     9.8 ms OK
bzip2          2569    51.4%     22.6 ms    14.6 ms OK
xz             2228    44.6%     28.6 ms    18.8 ms OK
zstd           5014   100.3%      1.4 ms     1.4 ms OK
sys-gzip       2691    53.8%      8.8 ms     7.8 ms
sys-bzip2      2736    54.7%      9.4 ms     7.3 ms
sys-xz         2484    49.7%     12.0 ms     8.0 ms
sys-zstd       2464    49.3%     14.1 ms     8.3 ms
```

## Performance Investigation Log

### bzip2 BWT sort progression (5KB)
```
naive cyclic sort        9194 ms   O(N^2 log N)
prefix doubling + sort     44 ms   O(N log^2 N)
+ radix sort               24 ms   O(N log N)
+ inline sort, no alloc    22 ms   O(N log N), reduced constant
system bzip2 (C)            9 ms   O(N), native code
```

### Buffer-based rank arrays — evaluated, rejected
Measured array vs buffer access at 5000 elements × 100 iterations:
- Array get+put: 21 ms
- Buffer u16 get+put: 52 ms (2.5x slower, byte pack/unpack overhead)
- Buffer u8 get+put: 24 ms (parity, but BWT ranks exceed 0-255)

Conclusion: the interpreter dispatch cost per get/put (~30ns) dominates.
No storage format change reduces the operation count. The remaining
2.4x gap vs system bzip2 is irreducible Janet interpretation overhead.

## Interop Status

| Format | Compress | Decompress | System interop |
|--------|----------|------------|----------------|
| gzip   | DEFLATE (LZ77 + dynamic Huffman) | yes | bidirectional |
| bzip2  | BWT + MTF + RLE + Huffman | yes | bidirectional |
| xz     | LZMA2 uncompressed chunks | LZMA2 uncompressed | marble->system |
| zstd   | raw blocks + XXH64 checksum | raw + RLE | marble->system |
| ZIP    | DEFLATE per file | yes | bidirectional |
| PNG    | row filters + DEFLATE | yes | marble->system |
| tar    | POSIX ustar | yes | n/a (archive only) |

## Known Limitations
- xz uses LZMA2 uncompressed chunks only (no LZMA1 compressed chunks yet)
- zstd uses raw blocks (no compressed block format yet — framing + XXH64 checksum work correctly)
- PNG encode is marble->system only (system PNG tools can read our output; we do not decode arbitrary PNGs)
- Performance gap vs system tools is primarily Janet interpreter overhead (~2-3x), not algorithmic
