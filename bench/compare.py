#!/usr/bin/env python3
"""Reads what bench/run.sh wrote and reports, per probe and format:
- speed: per-file time from a cold and a warm page cache;
- agreement: audio properties against ffmpeg (av-probe), tags against TagLib C++ (taglib-cpp).

  compare.py OUT_DIR [--mismatches FILE]

Mismatches go to FILE (JSON Lines, one per disagreeing field) for drilling into."""
import argparse
import json
import os
import re
import statistics
from collections import defaultdict

PROPS_REF = "av-probe"
TAGS_REF = "taglib-cpp"
TAGS = ["TITLE", "ARTIST", "ALBUM", "ALBUMARTIST", "DATE", "ORIGINALDATE", "GENRE",
        "TRACKNUMBER", "DISCNUMBER"]
LOSSLESS = {"flac", "alac", "pcm", "wavpack", "ape", "dsd", "tta"}


def load(path):
    rows = {}
    if os.path.exists(path):
        with open(path, encoding="utf-8", errors="replace") as f:
            for line in f:
                try:
                    row = json.loads(line)
                except json.JSONDecodeError:
                    continue
                rows[row["path"]] = row
    return rows


def ext(path):
    return path.rsplit(".", 1)[-1].lower()


def codec(name):
    """ffmpeg's codec names folded to the ones the probes use."""
    if not name:
        return None
    name = name.lower()
    if name.startswith("pcm_"):
        return "pcm"
    if name.startswith("dsd_"):
        return "dsd"
    return {"mp3float": "mp3", "mp2float": "mp2", "mp1float": "mp1",
            "wmav1": "wma1", "wmav2": "wma2", "wmapro": "wma-pro", "wmalossless": "wma-lossless",
            "wmavoice": "wma-voice", "musepack7": "musepack", "musepack8": "musepack"}.get(name, name)


def leading_int(value):
    m = re.match(r"\s*(\d+)", value or "")
    return int(m.group(1)) if m else None


def tag(row, key):
    values = (row.get("tags") or {}).get(key)
    if not values:
        return None
    value = values[0] if isinstance(values, list) else values
    value = value.strip()
    if key in ("TRACKNUMBER", "DISCNUMBER"):
        return leading_int(value)
    return value or None


def close(a, b, rel, absolute):
    return abs(a - b) <= max(absolute, rel * max(abs(a), abs(b)))


def check_props(row, ref):
    """Yields (field, ours, theirs, agrees) for the audio properties REF (ffmpeg) knows."""
    ref_codec = codec(ref.get("codec"))
    yield "codec", row.get("codec"), ref_codec, row.get("codec") == ref_codec
    for field in ("sample_rate", "channels"):
        if ref.get(field):
            yield field, row.get(field), ref[field], row.get(field) == ref[field]
    if ref_codec in LOSSLESS and ref.get("bits_per_sample"):
        yield ("bits_per_sample", row.get("bits_per_sample"), ref["bits_per_sample"],
               row.get("bits_per_sample") == ref["bits_per_sample"])
    if ref.get("duration"):
        ours = row.get("duration")
        yield "duration", ours, ref["duration"], ours is not None and close(ours, ref["duration"], 0.005, 0.5)
    ref_rate = ref.get("bit_rate") or ref.get("container_bit_rate")
    if ref_rate and ref_codec not in LOSSLESS:
        ours = row.get("bit_rate")
        yield "bit_rate", ours, ref_rate, ours is not None and close(ours, ref_rate, 0.05, 1000)


def check_tags(row, ref):
    for key in TAGS:
        theirs = tag(ref, key)
        ours = tag(row, key)
        if theirs is not None or ours is not None:
            yield key, ours, theirs, ours == theirs


def pct(n, d):
    return f"{100.0 * n / d:5.1f}%" if d else "    -"


def timing(out, probes, formats):
    lines = ["## Speed (ms per file, single thread)", "",
             "| probe | format | n | read | cold med | cold p95 | cold mean | warm med | warm p95 | warm mean |",
             "|---|---|--:|--:|--:|--:|--:|--:|--:|--:|"]
    for probe in probes:
        cold, warm = load(f"{out}/{probe}.cold.jsonl"), load(f"{out}/{probe}.warm.jsonl")
        if not cold:
            continue
        for fmt in formats + ["all"]:
            paths = [p for p in cold if fmt == "all" or ext(p) == fmt]
            if not paths:
                continue
            ok = [p for p in paths if cold[p]["ok"]]
            c = [cold[p]["ns"] / 1e6 for p in paths]
            w = [warm[p]["ns"] / 1e6 for p in paths if p in warm]
            q = lambda xs, f: f"{f(xs):.2f}" if xs else "-"
            p95 = lambda xs: sorted(xs)[int(0.95 * (len(xs) - 1))]
            lines.append(f"| {probe} | {fmt} | {len(paths)} | {pct(len(ok), len(paths))} | "
                         f"{q(c, statistics.median)} | {q(c, p95)} | {q(c, statistics.mean)} | "
                         f"{q(w, statistics.median)} | {q(w, p95)} | {q(w, statistics.mean)} |")
    return lines


def agreement(out, probes, formats, mismatches):
    props_ref, tags_ref = load(f"{out}/{PROPS_REF}.values.jsonl"), load(f"{out}/{TAGS_REF}.values.jsonl")
    lines = []
    # ffmpeg's tag keys aren't TagLib's, and its header-only probe fills in no stream properties: those
    # probes are references and speed baselines, not candidates here
    for title, ref_name, ref, check, skip in (
            ("Audio properties vs ffmpeg", PROPS_REF, props_ref, check_props, {"av-open"}),
            ("Tags vs TagLib C++", TAGS_REF, tags_ref, check_tags, {"av-open", "av-probe"})):
        lines += ["", f"## {title} (agreeing / compared)", ""]
        fields = None
        for probe in probes:
            if probe == ref_name or probe in skip:
                continue
            rows = load(f"{out}/{probe}.values.jsonl")
            if not rows:
                continue
            counts = defaultdict(lambda: [0, 0])  # (format, field) -> [agree, total]
            for path, row in rows.items():
                theirs = ref.get(path)
                if not (theirs and theirs.get("ok")):
                    continue
                for field, ours, their_value, agrees in check(row if row.get("ok") else {}, theirs):
                    for fmt in (ext(path), "all"):
                        counts[(fmt, field)][1] += 1
                        counts[(fmt, field)][0] += agrees
                    if not agrees and mismatches:
                        mismatches.write(json.dumps({"probe": probe, "path": path, "field": field,
                                                     "ours": ours, "ref": their_value},
                                                    ensure_ascii=False) + "\n")
            fields = fields or sorted({f for (_, f) in counts}, key=lambda f: (f not in TAGS, f))
            present = [f for f in fields if any(counts[(fmt, f)][1] for fmt in formats)]
            lines += [f"### {probe}", "", "| format | " + " | ".join(present) + " |",
                      "|---|" + "--:|" * len(present)]
            for fmt in formats + ["all"]:
                cells = [f"{pct(*counts[(fmt, f)])} ({counts[(fmt, f)][1]})" if counts[(fmt, f)][1] else "-"
                         for f in present]
                if any(c != "-" for c in cells):
                    lines.append(f"| {fmt} | " + " | ".join(cells) + " |")
            lines.append("")
    return lines


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("out")
    parser.add_argument("--mismatches")
    args = parser.parse_args()
    probes = sorted({f.split(".")[0] for f in os.listdir(args.out) if f.endswith(".jsonl")},
                    key=lambda p: ["av-open", "av-probe", "taglib-cpp", "new-lisp"].index(p)
                    if p in ["av-open", "av-probe", "taglib-cpp", "new-lisp"] else 99)
    any_rows = load(f"{args.out}/{probes[0]}.cold.jsonl")
    by_count = defaultdict(int)
    for p in any_rows:
        by_count[ext(p)] += 1
    formats = sorted(by_count, key=lambda f: -by_count[f])
    mismatches = open(args.mismatches, "w", encoding="utf-8") if args.mismatches else None
    print("\n".join(timing(args.out, probes, formats) + agreement(args.out, probes, formats, mismatches)))
    if mismatches:
        mismatches.close()


if __name__ == "__main__":
    main()
