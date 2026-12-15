#!/bin/sh
# Runs every probe over a corpus: once for values, then twice for time, first from a cold page cache
# (each file's pages dropped beforehand) and again warm. Results land in OUT_DIR/<probe>.{values,cold,warm}.jsonl
# for bench/compare.py.
#
#   run.sh CORPUS OUT_DIR [PROBE...]
# PROBE is one of the names below; all of them when none is given.
set -eu
corpus=$1 out=$2
shift 2
here=$(cd "$(dirname "$0")" && pwd)
bin=${BENCH_BIN:-/bench}
mkdir -p "$out"

# LISP PROBE-FILE [SYSTEM-DIR] ARGS...: SYSTEM-DIR, when not "-", is put first in ASDF's search.
lisp() {
  probe_file=$1 system_dir=$2
  shift 2
  sbcl --dynamic-space-size 4096 --noinform --non-interactive --no-userinit \
       --load /root/quicklisp/setup.lisp \
       --eval "(unless (string= \"$system_dir\" \"-\") (push #p\"$system_dir/\" asdf:*central-registry*))" \
       --load "$here/jsonl.lisp" --load "$here/$probe_file" "$@" 2>/dev/null \
    | grep '^{'
}

probe() {
  name=$1
  shift
  case $name in
    av-open) "$bin/avprobe" --mode open "$@" ;;
    av-probe) "$bin/avprobe" --mode probe "$@" ;;
    taglib-cpp) "$bin/tagprobe" "$@" ;;
    new-lisp) lisp probe-new.lisp - "$@" ;;
    *) echo "unknown probe $name" >&2; exit 2 ;;
  esac
}

probes=${*:-av-open av-probe taglib-cpp new-lisp}
for p in $probes; do
  echo "== $p" >&2
  probe "$p" --values < "$corpus" > "$out/$p.values.jsonl"
  "$bin/evict" < "$corpus"
  probe "$p" < "$corpus" > "$out/$p.cold.jsonl"
  probe "$p" < "$corpus" > "$out/$p.warm.jsonl"
done
