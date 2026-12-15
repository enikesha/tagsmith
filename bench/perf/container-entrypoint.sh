#!/bin/sh
# Runs inside the tagsmith-perf container: populates dataset on container-local disk (/bench-work)
# for fair native Linux I/O (no host bind-mount distortion), runs all benchmarks, and writes the
# report and SVG charts back to /repo/docs (or --docs-dir).
set -eu

git config --global --add safe.directory /repo 2>/dev/null || true

WORK_DIR=/bench-work
CACHE_DIR=${BENCH_CACHE_DIR:-/cache}
DATASET_DIR="$WORK_DIR/dataset"
RESULTS_DIR="$WORK_DIR/results"
DOCS_DIR="/repo/docs"
SAVE_JSON=""

LOCAL_DIR=""
FORMATS=""
TRACKS="9"
PER_FORMAT="10"
MIN_SIZE_KB="64"
SEED="42"
READ_ROUNDS="7"
READ_WARMUP="2"
WRITE_TRIALS="3"

while [ $# -gt 0 ]; do
  case "$1" in
    --local) LOCAL_DIR=$2; shift 2 ;;
    --formats) FORMATS=$2; shift 2 ;;
    --tracks) TRACKS=$2; shift 2 ;;
    --per-format) PER_FORMAT=$2; shift 2 ;;
    --min-size-kb) MIN_SIZE_KB=$2; shift 2 ;;
    --seed) SEED=$2; shift 2 ;;
    --read-rounds) READ_ROUNDS=$2; shift 2 ;;
    --read-warmup) READ_WARMUP=$2; shift 2 ;;
    --write-trials) WRITE_TRIALS=$2; shift 2 ;;
    --docs-dir) DOCS_DIR=$2; shift 2 ;;
    --no-docs) DOCS_DIR=""; shift ;;
    --save-json) SAVE_JSON=$2; shift 2 ;;
    *) echo "Unknown option: $1" >&2; exit 2 ;;
  esac
done

mkdir -p "$WORK_DIR" "$CACHE_DIR" "$DATASET_DIR" "$RESULTS_DIR"

# Precompile Tagsmith FASLs once into container-local ASDF cache
sbcl --noinform --non-interactive \
     --eval '(require :asdf)' \
     --eval '(asdf:load-asd #p"/repo/tagsmith.asd")' \
     --eval '(asdf:load-system :tagsmith)' >/dev/null

# 1. Populate dataset onto container-local filesystem
set -- python3 -B /repo/bench/perf/populate_dataset.py --out "$DATASET_DIR" --cache "$CACHE_DIR"
if [ -n "$LOCAL_DIR" ]; then
  set -- "$@" --local "$LOCAL_DIR" --copy-local --per-format "$PER_FORMAT" --min-size-kb "$MIN_SIZE_KB" --seed "$SEED"
else
  set -- "$@" --tracks "$TRACKS"
fi
if [ -n "$FORMATS" ]; then
  set -- "$@" --formats "$FORMATS"
fi
"$@"

# 2. Run benchmarks & generate report + SVG charts
set -- python3 -B /repo/bench/perf/run_benchmarks.py \
       --dataset "$DATASET_DIR" \
       --out "$RESULTS_DIR" \
       --taglib-bin "${TAGLIB_BENCH_BIN:-/usr/local/bin/taglib_bench}" \
       --read-rounds "$READ_ROUNDS" \
       --read-warmup "$READ_WARMUP" \
       --write-trials "$WRITE_TRIALS"
if [ -n "$DOCS_DIR" ]; then
  set -- "$@" --docs-dir "$DOCS_DIR"
fi
"$@"

if [ -n "$SAVE_JSON" ]; then
  mkdir -p "$(dirname "$SAVE_JSON")"
  cp "$RESULTS_DIR/results.json" "$SAVE_JSON"
  echo "Saved raw JSON -> $SAVE_JSON" >&2
fi
