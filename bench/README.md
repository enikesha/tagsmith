# Benchmarks and opt-in verification tools

Optional probes, corpus verifiers, and interoperability harnesses. None of these tools add runtime
dependencies to `tagsmith` or run as part of `(asdf:test-system :tagsmith)`.

## Containerized performance benchmarks (Tagsmith vs TagLib C++ vs Mutagen)

`bench/perf/` provides a reproducible Docker-based benchmark suite comparing `tagsmith` (SBCL),
TagLib C++ 2.3.2 (`-O3`, native `FileRef` API), and Mutagen 1.48.1 across 9 real-world container
formats (`FLAC`, `MP3`, `M4A`, `Ogg Vorbis`, `Ogg Opus`, `WAV`, `AIFF`, `WavPack`, `WMA`) and
6 tagging operations (metadata read, artwork extraction, small edit, 10-field batch edit, no-op
sync, and heavy cover-art replacement):

```sh
# Populate real-world public dataset (Xiph.org Sintel CC-BY FLAC album) and run all benchmarks in Docker
./bench/perf/run-in-docker.sh

# Or sample a local music library (mounted read-only; writes run on disposable copies inside container)
./bench/perf/run-in-docker.sh --local ~/Music --per-format 10
```

The container (`bench/perf/Dockerfile`) runs all three engines on container-local Linux storage to
avoid host bind-mount I/O distortion, verifies persisted write outputs across all formats, and
regenerates [docs/benchmarks.md](../docs/benchmarks.md) and `docs/benchmarks/*.svg`.

## Native versus portable I/O

`probe-io.lisp` times warm, complete reads, with no process start or compilation in the timed
interval. It takes paths as arguments or one per line on stdin and prints the selected backend.
Use separate ASDF caches to keep forced benchmark compiles out of your normal cache. For example,
on SBCL:

```sh
scratch=$(mktemp -d)
XDG_CACHE_HOME="$scratch/native" sbcl --script bench/probe-io.lisp t/fixtures/*.flac t/fixtures/*.mp3
XDG_CACHE_HOME="$scratch/portable" TAGSMITH_PORTABLE_IO=1 sbcl --script bench/probe-io.lisp t/fixtures/*.flac t/fixtures/*.mp3
rm -rf "$scratch"
```

The probe selects the stream backend by adding `:tagsmith-portable-io` to `*features*` before
compilation. To time a different Lisp implementation, load the probe after making ASDF available.
`TAGSMITH_ROUNDS` controls the number of passes per trial; the probe reports the median of five
trials.

## Opt-in public test-corpus verification

`public_corpus.py` shallow-clones (with git sparse checkout) external public audio-metadata test
suites into a cache outside this repository and validates both the reader (`probe-read.lisp`) and
writer (`probe-update.lisp`) on disposable copies:

```sh
python3 -B bench/public_corpus.py --list-suites
python3 -B bench/public_corpus.py --out /tmp/public-corpus-native
python3 -B bench/public_corpus.py --out /tmp/public-corpus-streams --portable --offline
python3 -B bench/public_corpus.py --suite all --out /tmp/public-corpus-all
python3 -B bench/public_corpus.py --dir /path/to/local/samples --out /tmp/local-samples
```

Default suites are `taglib` (`TagLib/TagLib` `tests/data`), `mutagen` (`quodlibet/mutagen`
`tests/data`), and `flac-rfc9639` (`ietf-wg-cellar/flac-test-files` `subset`/`uncommon`/`faulty`).
Additional suites (`lofty`, `music-metadata`, `jamp3`) are available via `--suite` or `--suite all`.
Cached clones live under `/tmp/tagsmith-public-corpora` by default (`--cache` overrides; `--refresh`
updates from origin; `--offline` reuses cached checkouts without network access).

What it checks:
- **Reader contract**: every file must return a valid snapshot, `nil` (unrecognized), or
  `tagsmith:malformed-file`—never an unhandled error, timeout, or broken `read-picture-data` read.
- **Differential references** (auto-enabled when available; disable with `--no-ref`, `--no-docker`,
  or `--no-ffprobe`): compares audio properties against `ffprobe`, core tags against the optional
  TagLib C++ Docker image (`taglib-reference:2.3.2`), and records discrepancies in `mismatches.jsonl`.
- **Writer round-trip & refusal safety** (`--mode all` or `write`): edits disposable copies with a
  patch (and optional `--check-pictures` PNG cover round-trip + no-op check), verifies logical tags,
  picture byte identity, preserved audio properties, repeated-patch byte/inode no-op, unchanged
  `ffmpeg` PCM SHA-256 (when the original decodes cleanly), TagLib C++ readability after write, and
  byte/inode preservation on every expected refusal (`unsupported-tag-update` or `malformed-file`).

## TagLib C++ reference image

The optional `bench/Taglib.Dockerfile` builds TagLib C++ 2.3.2 with `pytaglib` 3.2.0 for
cross-reader interoperability checks:

```sh
docker build -f bench/Taglib.Dockerfile -t taglib-reference:2.3.2 .
docker run --rm --network none --entrypoint python3 \
  -v "$PWD:/repo:ro" -v "$CASES:/cases:ro" taglib-reference:2.3.2 \
  /repo/bench/ref/taglib_prebuilt.py --verify-patch /cases/before.flac /cases/after.flac \
  '[["TITLE","Changed"],["GENRE","Ambient","Electronic"],["COMMENT"]]'
```

Override the Docker images used by the Python harnesses via `TAGLIB_DOCKER_IMAGE` (default
`taglib-reference:2.3.2`) and `MUTAGEN_DOCKER_IMAGE` (default `mutagen-reference:latest`).

## Corpus acceptance and MP4 interop probes

`acceptance.py` runs sequential small/grow/remove edits, independent raw preservation checks,
decoded sample checks, no-op byte/inode checks, and input-side seek comparisons over a local corpus
directory and/or supplementary codec/chain/multiplex fixtures:

```sh
python3 -B bench/acceptance.py --corpus /path/to/corpus --out /tmp/my-native-run --fixtures
python3 -B bench/acceptance.py --corpus /path/to/corpus --out /tmp/my-stream-run --portable --fixtures
python3 -B bench/mp4_interop.py --out /tmp/my-mp4-interop-native
python3 -B -m unittest discover -s bench -p 'test_*.py' -v
```

`--limit 0 --fixtures` runs only the supplementary layouts without a local corpus.

## Writer allocation profiling and FLAC write probe

`probe-allocations.lisp` (SBCL-only) profiles writer allocations on disposable copies:

```sh
sbcl --script bench/probe-allocations.lisp track.flac track.opus
TAGSMITH_PROFILE_COMMENT_SIZE=1048576 TAGSMITH_PROFILE_MAX_EDIT_BYTES=3211264 \
  sbcl --script bench/probe-allocations.lisp t/fixtures/opus.opus t/fixtures/flac-cover.flac
TAGSMITH_PROFILE_GC=1 sbcl --script bench/probe-allocations.lisp track.opus
```

`probe-write.lisp` validates native FLAC writes against `flac -ts`, `metaflac`, encoded frame
ranges, and `ffmpeg` decoded PCM hashes on disposable copies:

```sh
sbcl --non-interactive --load bench/probe-write.lisp --end-toplevel-options \
  t/fixtures/flac-16-44.flac t/fixtures/flac-cover.flac
```

## Reader comparison probes

`bench/ref/` contains C/C++ reference probes (`avprobe`, `tagprobe`, `evict`) and `bench/run.sh` /
`bench/compare.py` compare cold/warm read times and field agreement across `av-open`, `av-probe`,
`taglib-cpp`, and `new-lisp`.
