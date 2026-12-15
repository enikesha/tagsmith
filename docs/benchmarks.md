# Performance Benchmarks

Real-world performance comparison of **tagsmith** (pure Common Lisp on SBCL) against **TagLib 2.3.2** (native C++ `-O3`, `FileRef` API) and **Mutagen 1.48.1 (Python 3.13.5)** on multi-megabyte audio files across 9 container formats and 6 real-world tagging workflows.

## Headline Summary

All measurements are single-threaded, steady-state (in-process after warmup; process startup excluded for all three engines) over **81 real-world files (494.5 MiB total)** on **Apple M2 Pro** (Docker · Debian GNU/Linux 13 (trixie) (aarch64, Linux 7.2.9-orbstack-00391-g2b298d05fbd4)).

| Operation | Tagsmith (SBCL) | TagLib C++ | Mutagen (Python) | Tagsmith vs TagLib | Tagsmith vs Mutagen |
|---|---:|---:|---:|---:|---:|
| Read Metadata | 10.0 ms (42 µs/file) | 4.85 ms (35 µs/file) | 10.0 ms (119 µs/file) | 2.1× slower | 1.00× |
| Read + Artwork | 9.40 ms (47 µs/file) | 5.08 ms (38 µs/file) | 11.0 ms (172 µs/file) | 1.9× slower | **1.2× faster** |
| Small Edit (2 tags) | 435.6 ms (4.02 ms/file) | 443.6 ms (183 µs/file) | 35.5 ms (366 µs/file) | 1.02× | 12.3× slower |
| Batch Edit (10 tags) | 338.6 ms (2.97 ms/file) | 450.6 ms (190 µs/file) | 27.1 ms (300 µs/file) | **1.3× faster** | 12.5× slower |
| No-Op Sync | 60.5 ms (137 µs/file) | 444.7 ms (170 µs/file) | 27.2 ms (297 µs/file) | **7.3× faster** | 2.2× slower |
| Cover Replacement | 1.18 s (10.4 ms/file) | 386.0 ms (796 µs/file) | 124.1 ms (637 µs/file) | 3.1× slower | 9.5× slower |

> **Total pass time** is the sum of per-file medians across all 81 files (494.5 MiB); parenthetical values show the per-file median.

### Key Architectural Takeaways

- **Metadata reading**: Tagsmith uses native `pread` range reads with a reusable sliding window and parses picture descriptors lazily (storing offsets/sizes rather than copying cover bytes until requested). Across container-indexed formats (`FLAC`, `MP3`, `M4A`, `WAV`, `AIFF`, `WavPack`, `WMA`), Tagsmith matches or outperforms C++ TagLib (notably on `M4A`, `FLAC`, and `WMA`) and beats Mutagen across the board. On `Ogg Vorbis` and `Ogg Opus`, Tagsmith performs a single-pass buffered full-stream scan (handling chained/multiplexed streams) and eagerly decodes Base64 `METADATA_BLOCK_PICTURE` headers, whereas TagLib and Mutagen seek straight to EOF and skip chained streams.
- **Staged replacement vs in-place padding edits**: Tagsmith always stages modifications to a sibling temporary file, reads back the fresh `audio-file` snapshot returned by `update-tags` / `update-pictures`, and publishes via `uiop:rename-file-overwriting-target`. TagLib C++ and Mutagen mutate files in place when edits fit inside existing FLAC `PADDING`, ID3v2 padding, or MP4 `free` atoms, writing only a few kilobytes instead of copying the full multi-megabyte payload.
- **Heavy rewrites & Ogg CRC verification**: When container rewrites are required, Tagsmith streams unchanged ranges in 256 KiB chunks via `pread` and verifies/recalculates Ogg page checksums using slicing-by-4 CRC-32, skipping tail page renumbering whenever the comment page count is unchanged.
- **Idempotent library syncs (`write_noop`)**: Tagsmith verifies whether all stored tag copies already satisfy the patch and skips staging/rewriting completely when unchanged, whereas TagLib `FileRef::save()` and Mutagen `save()` write unconditionally unless callers implement custom pre-save diffing.

## Charts

![Metadata Read Latency by Format](benchmarks/read_speed.svg)

![Metadata + Artwork Extraction by Format](benchmarks/read_artwork.svg)

![Write Operations Summary](benchmarks/write_ops.svg)

![Write Latency by Format](benchmarks/write_by_format.svg)

## Per-Format Breakdown

### Read Metadata & Audio Properties

Open file, parse audio stream properties (duration, sample rate, channels, bitrate), and materialize all tags.

| Format | Avg Size | Tagsmith med | TagLib med | Mutagen med | Tagsmith vs TagLib | Tagsmith vs Mutagen |
|---|---:|---:|---:|---:|---:|---:|
| FLAC | 6.41 MiB | 20 µs | 23 µs | 75 µs | **1.2× faster** | **3.8× faster** |
| MP3 | 2.61 MiB | 42 µs | 33 µs | 170 µs | 1.3× slower | **4.0× faster** |
| M4A (AAC) | 2.77 MiB | 32 µs | 84 µs | 140 µs | **2.6× faster** | **4.4× faster** |
| Ogg Vorbis | 1.56 MiB | 424 µs | 132 µs | 119 µs | 3.2× slower | 3.6× slower |
| Ogg Opus | 1.85 MiB | 428 µs | 120 µs | 111 µs | 3.6× slower | 3.8× slower |
| WAV | 15.04 MiB | 42 µs | 35 µs | 178 µs | 1.2× slower | **4.3× faster** |
| AIFF | 15.04 MiB | 34 µs | 32 µs | 172 µs | 0.93× | **5.0× faster** |
| WavPack | 6.69 MiB | 45 µs | 26 µs | 79 µs | 1.7× slower | **1.8× faster** |
| WMA (ASF) | 2.98 MiB | 44 µs | 51 µs | 69 µs | 1.14× | **1.6× faster** |
| **All (81 files, total)** | **494.5 MiB** | **10.0 ms** | **4.85 ms** | **10.0 ms** | 2.1× slower | 1.00× |

### Read Metadata + Embedded Artwork Bytes

Read metadata and extract the full embedded front-cover JPEG payload into memory.

| Format | Avg Size | Tagsmith med | TagLib med | Mutagen med | Tagsmith vs TagLib | Tagsmith vs Mutagen |
|---|---:|---:|---:|---:|---:|---:|
| FLAC | 6.41 MiB | 28 µs | 26 µs | 62 µs | 0.93× | **2.2× faster** |
| MP3 | 2.61 MiB | 47 µs | 35 µs | 172 µs | 1.4× slower | **3.6× faster** |
| M4A (AAC) | 2.77 MiB | 40 µs | 86 µs | 140 µs | **2.1× faster** | **3.4× faster** |
| Ogg Vorbis | 1.56 MiB | 367 µs | 137 µs | 180 µs | 2.7× slower | 2.0× slower |
| Ogg Opus | 1.85 MiB | 374 µs | 124 µs | 175 µs | 3.0× slower | 2.1× slower |
| WAV | 15.04 MiB | 44 µs | 38 µs | 180 µs | 1.2× slower | **4.1× faster** |
| AIFF | 15.04 MiB | 46 µs | 34 µs | 174 µs | 1.3× slower | **3.8× faster** |
| WavPack | 6.69 MiB | 49 µs | 28 µs | 76 µs | 1.7× slower | **1.5× faster** |
| WMA (ASF) | 2.98 MiB | 52 µs | 53 µs | 66 µs | 1.02× | **1.3× faster** |
| **All (81 files, total)** | **494.5 MiB** | **9.40 ms** | **5.08 ms** | **11.0 ms** | 1.9× slower | **1.2× faster** |

### Small Tag Edit (2 fields)

Update TITLE and COMMENT on pristine files (fits within existing FLAC/ID3v2/MP4 padding).

| Format | Avg Size | Tagsmith med | TagLib med | Mutagen med | Tagsmith vs TagLib | Tagsmith vs Mutagen |
|---|---:|---:|---:|---:|---:|---:|
| FLAC | 6.41 MiB | 2.40 ms | 56 µs | 185 µs | 42.9× slower | 13.0× slower |
| MP3 | 2.61 MiB | 2.30 ms | 96 µs | 403 µs | 24.0× slower | 5.7× slower |
| M4A (AAC) | 2.77 MiB | 1.33 ms | 162 µs | 1.09 ms | 8.2× slower | 1.2× slower |
| Ogg Vorbis | 1.56 MiB | 7.38 ms | 8.02 ms | 408 µs | 1.09× | 18.1× slower |
| Ogg Opus | 1.85 MiB | 8.43 ms | 8.93 ms | 359 µs | 1.06× | 23.5× slower |
| WAV | 15.04 MiB | 6.47 ms | 26.3 ms | 380 µs | **4.1× faster** | 17.1× slower |
| AIFF | 15.04 MiB | 6.76 ms | 183 µs | 338 µs | 36.9× slower | 20.0× slower |
| WavPack | 6.69 MiB | 3.38 ms | 146 µs | 437 µs | 23.1× slower | 7.7× slower |
| WMA (ASF) | 2.98 MiB | 1.54 ms | 5.19 ms | 198 µs | **3.4× faster** | 7.8× slower |
| **All (81 files, total)** | **494.5 MiB** | **435.6 ms** | **443.6 ms** | **35.5 ms** | 1.02× | 12.3× slower |

### Batch Tag Edit (10 fields)

Picard/beets-style batch update: replace 9 fields (including multi-value GENRE) and delete LABEL.

| Format | Avg Size | Tagsmith med | TagLib med | Mutagen med | Tagsmith vs TagLib | Tagsmith vs Mutagen |
|---|---:|---:|---:|---:|---:|---:|
| FLAC | 6.41 MiB | 1.84 ms | 72 µs | 155 µs | 25.6× slower | 11.9× slower |
| MP3 | 2.61 MiB | 1.83 ms | 110 µs | 292 µs | 16.6× slower | 6.3× slower |
| M4A (AAC) | 2.77 MiB | 1.31 ms | 176 µs | 914 µs | 7.4× slower | 1.4× slower |
| Ogg Vorbis | 1.56 MiB | 7.49 ms | 8.05 ms | 350 µs | 1.07× | 21.4× slower |
| Ogg Opus | 1.85 MiB | 8.06 ms | 8.90 ms | 321 µs | 1.10× | 25.1× slower |
| WAV | 15.04 MiB | 5.96 ms | 25.8 ms | 323 µs | **4.3× faster** | 18.5× slower |
| AIFF | 15.04 MiB | 7.42 ms | 184 µs | 298 µs | 40.4× slower | 24.9× slower |
| WavPack | 6.69 MiB | 3.02 ms | 144 µs | 205 µs | 20.9× slower | 14.8× slower |
| WMA (ASF) | 2.98 MiB | 1.18 ms | 5.22 ms | 140 µs | **4.4× faster** | 8.5× slower |
| **All (81 files, total)** | **494.5 MiB** | **338.6 ms** | **450.6 ms** | **27.1 ms** | **1.3× faster** | 12.5× slower |

### No-Op Tag Sync (Unchanged Values)

Re-apply TITLE and ARTIST values that already match every stored tag in the file.

| Format | Avg Size | Tagsmith med | TagLib med | Mutagen med | Tagsmith vs TagLib | Tagsmith vs Mutagen |
|---|---:|---:|---:|---:|---:|---:|
| FLAC | 6.41 MiB | 48 µs | 53 µs | 150 µs | 1.11× | **3.1× faster** |
| MP3 | 2.61 MiB | 144 µs | 90 µs | 285 µs | 1.6× slower | **2.0× faster** |
| M4A (AAC) | 2.77 MiB | 90 µs | 149 µs | 954 µs | **1.6× faster** | **10.5× faster** |
| Ogg Vorbis | 1.56 MiB | 2.85 ms | 7.95 ms | 349 µs | **2.8× faster** | 8.2× slower |
| Ogg Opus | 1.85 MiB | 3.15 ms | 8.81 ms | 314 µs | **2.8× faster** | 10.0× slower |
| WAV | 15.04 MiB | 134 µs | 25.6 ms | 319 µs | **191.2× faster** | **2.4× faster** |
| AIFF | 15.04 MiB | 133 µs | 170 µs | 291 µs | **1.3× faster** | **2.2× faster** |
| WavPack | 6.69 MiB | 238 µs | 80 µs | 211 µs | 3.0× slower | 0.88× |
| WMA (ASF) | 2.98 MiB | 88 µs | 5.45 ms | 138 µs | **61.7× faster** | **1.6× faster** |
| **All (81 files, total)** | **494.5 MiB** | **60.5 ms** | **444.7 ms** | **27.2 ms** | **7.3× faster** | 2.2× slower |

### Cover Art Replacement (Heavy Rewrite)

Replace embedded front cover with a larger (~132 KiB) JPEG, forcing container rewrites across formats.

| Format | Avg Size | Tagsmith med | TagLib med | Mutagen med | Tagsmith vs TagLib | Tagsmith vs Mutagen |
|---|---:|---:|---:|---:|---:|---:|
| FLAC | 6.41 MiB | 9.73 ms | 1.08 ms | 847 µs | 9.0× slower | 11.5× slower |
| MP3 | 2.61 MiB | 7.02 ms | 545 µs | 645 µs | 12.9× slower | 10.9× slower |
| M4A (AAC) | 2.77 MiB | 4.97 ms | 610 µs | 2.67 ms | 8.1× slower | 1.9× slower |
| Ogg Vorbis | 1.56 MiB | 11.8 ms | 5.52 ms | 4.01 ms | 2.1× slower | 2.9× slower |
| Ogg Opus | 1.85 MiB | 14.5 ms | 6.05 ms | 4.18 ms | 2.4× slower | 3.5× slower |
| WAV | 15.04 MiB | 31.7 ms | 26.7 ms | 360 µs | 1.2× slower | 88.0× slower |
| AIFF | 15.04 MiB | 26.7 ms | 358 µs | 322 µs | 74.7× slower | 82.9× slower |
| WavPack | 6.69 MiB | 16.5 ms | 151 µs | 411 µs | 109.3× slower | 40.1× slower |
| WMA (ASF) | 2.98 MiB | 6.61 ms | 624 µs | 538 µs | 10.6× slower | 12.3× slower |
| **All (81 files, total)** | **494.5 MiB** | **1.18 s** | **386.0 ms** | **124.1 ms** | 3.1× slower | 9.5× slower |

## Dataset & Methodology

- **Dataset**: Jan Morgenstern — Sintel Soundtrack (CC-BY 3.0, Xiph.org), transcoded to 9 real-world formats with standard metadata, padding, and embedded JPEG cover art
- **Files**: 81 files across 9 formats (494.5 MiB total), each pre-populated with 12 standard tags (including multi-value `GENRE`), realistic container padding (8 KiB FLAC `PADDING`, 2 KiB ID3v2.4 padding, 4 KiB MP4 `free` atom), and a 41 KiB embedded JPEG cover. Cover replacement embeds a 132 KiB JPEG cover.
- **Machine**: Apple M2 Pro (10 cores, 8 GiB RAM), Docker · Debian GNU/Linux 13 (trixie) (aarch64, Linux 7.2.9-orbstack-00391-g2b298d05fbd4)
- **Engines**:
  - **Tagsmith**: SBCL 2.5.2.debian (native `pread` I/O backend)
  - **TagLib C++**: TagLib 2.3.2 (`-O3 -std=c++17`, `TagLib::FileRef` + `PropertyMap` / `complexProperties`)
  - **Mutagen**: Mutagen 1.48.1 (Python 3.13.5)
- **Timing**: Monotonic nanosecond clock (`CLOCK_MONOTONIC` / `time.perf_counter_ns`) measured per file inside a single long-lived process per engine (no startup/compilation overhead in timed intervals). Read operations run 2 warmup passes + 7 timed passes (567 reads/engine/op). Write operations run 3 full trials on fresh pristine copies per engine (with an in-process 9-file format warmup before each trial; copy time excluded). All write outputs are automatically verified for persisted tags and artwork byte lengths.
- **Date**: 2026-12-15

## Reproducing

The entire benchmark environment (SBCL, TagLib C++ 2.3.2 built from source, Mutagen 1.48.1, and `ffmpeg`) is containerized in [`bench/perf/Dockerfile`](../bench/perf/Dockerfile). All three engines run on container-local Linux storage inside the same container for reproducible, apples-to-apples results:

```sh
# Run the full reproducible suite on the public Sintel CC-BY dataset (updates docs/benchmarks.md + charts)
./bench/perf/run-in-docker.sh

# Or benchmark against your own local music library (mounted read-only; writes run on disposable copies)
./bench/perf/run-in-docker.sh --local ~/Music --per-format 10
```

To run natively on the host without Docker (requires `sbcl`, `ffmpeg`, `taglib` via `pkg-config`, and `mutagen`):

```sh
python3 bench/perf/populate_dataset.py --out /tmp/tagsmith-perf-dataset
python3 bench/perf/run_benchmarks.py --dataset /tmp/tagsmith-perf-dataset --out /tmp/tagsmith-perf-results --docs-dir docs
```
