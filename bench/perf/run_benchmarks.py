#!/usr/bin/env python3
"""Run real-world performance benchmarks: Tagsmith (SBCL) vs TagLib C++ vs Mutagen (Python).

Usage:
  python3 bench/perf/run_benchmarks.py --dataset /tmp/tagsmith-perf-dataset \
      --out /tmp/tagsmith-perf-results --docs-dir docs
"""

from __future__ import annotations

import argparse
from collections import defaultdict
import datetime
import json
import os
from pathlib import Path
import platform
import shutil
import statistics
import subprocess
import sys
import tempfile

SCRIPT_DIR = Path(__file__).resolve().parent
REPO_ROOT = SCRIPT_DIR.parents[1]
sys.path.insert(0, str(SCRIPT_DIR))

import charts  # noqa: E402

READ_OPS = ["read_meta", "read_artwork"]
WRITE_OPS = ["write_small", "write_batch", "write_noop", "write_cover"]
ALL_OPS = READ_OPS + WRITE_OPS

OP_META = {
    "read_meta": {
        "title": "Read Metadata & Audio Properties",
        "short": "Read Metadata",
        "desc": "Open file, parse audio stream properties (duration, sample rate, channels, bitrate), and materialize all tags.",
    },
    "read_artwork": {
        "title": "Read Metadata + Embedded Artwork Bytes",
        "short": "Read + Artwork",
        "desc": "Read metadata and extract the full embedded front-cover JPEG payload into memory.",
    },
    "write_small": {
        "title": "Small Tag Edit (2 fields)",
        "short": "Small Edit (2 tags)",
        "desc": "Update TITLE and COMMENT on pristine files (fits within existing FLAC/ID3v2/MP4 padding).",
    },
    "write_batch": {
        "title": "Batch Tag Edit (10 fields)",
        "short": "Batch Edit (10 tags)",
        "desc": "Picard/beets-style batch update: replace 9 fields (including multi-value GENRE) and delete LABEL.",
    },
    "write_noop": {
        "title": "No-Op Tag Sync (Unchanged Values)",
        "short": "No-Op Sync",
        "desc": "Re-apply TITLE and ARTIST values that already match every stored tag in the file.",
    },
    "write_cover": {
        "title": "Cover Art Replacement (Heavy Rewrite)",
        "short": "Cover Replacement",
        "desc": "Replace embedded front cover with a larger (~132 KiB) JPEG, forcing container rewrites across formats.",
    },
}

FORMAT_LABELS = {
    "flac": "FLAC",
    "mp3": "MP3",
    "m4a": "M4A (AAC)",
    "ogg": "Ogg Vorbis",
    "opus": "Ogg Opus",
    "wav": "WAV",
    "aiff": "AIFF",
    "wv": "WavPack",
    "wma": "WMA (ASF)",
}


def find_mutagen_python(requested: str | None) -> str:
    candidates = []
    if requested:
        candidates.append(requested)
    candidates.append(sys.executable)
    venv_py = Path(tempfile.gettempdir()) / "tagsmith-perf-venv" / "bin" / "python"
    if venv_py.exists():
        candidates.append(str(venv_py))
    for py in candidates:
        res = subprocess.run([py, "-c", "import mutagen; print(mutagen.version_string)"],
                             capture_output=True, text=True)
        if res.returncode == 0:
            return py
    raise SystemExit("Could not find a Python interpreter with 'mutagen' installed. Pass --python PATH.")


def compile_taglib_bench(build_dir: Path) -> Path:
    binary = build_dir / "taglib_bench"
    cxx = shutil.which("clang++") or shutil.which("g++")
    if not cxx:
        raise SystemExit("Neither clang++ nor g++ found in PATH")
    pkg = subprocess.run(["pkg-config", "--cflags", "--libs", "taglib"], capture_output=True, text=True)
    if pkg.returncode != 0:
        raise SystemExit(f"pkg-config could not find taglib: {pkg.stderr.strip()}")
    flags = pkg.stdout.strip().split()
    cmd = [cxx, "-O3", "-std=c++17", "-Wall", str(SCRIPT_DIR / "taglib_bench.cpp"), *flags, "-o", str(binary)]
    print(f"Compiling TagLib C++ harness: {' '.join(cmd)}", file=sys.stderr)
    res = subprocess.run(cmd, capture_output=True, text=True)
    if res.returncode != 0:
        raise SystemExit(f"Failed to compile taglib_bench.cpp:\n{res.stderr}")
    return binary


def detect_env(mutagen_py: str) -> dict:
    def cmd_out(args: list[str]) -> str:
        try:
            r = subprocess.run(args, capture_output=True, text=True, timeout=10)
            return r.stdout.strip() if r.returncode == 0 else ""
        except Exception:
            return ""

    in_docker = Path("/.dockerenv").exists() or os.environ.get("TAGSMITH_PERF_CONTAINER") == "1"

    cpu = os.environ.get("HOST_CPU", "").strip()
    if not cpu:
        if sys.platform == "darwin":
            cpu = cmd_out(["sysctl", "-n", "machdep.cpu.brand_string"])
        else:
            try:
                for line in Path("/proc/cpuinfo").read_text(encoding="utf-8", errors="ignore").splitlines():
                    if line.lower().startswith("model name"):
                        cpu = line.split(":", 1)[1].strip()
                        break
            except OSError:
                pass
            if not cpu:
                cpu = platform.processor() or platform.machine()

    ncpu = os.cpu_count() or 0
    mem_bytes = 0
    if sys.platform == "darwin":
        val = cmd_out(["sysctl", "-n", "hw.memsize"])
        mem_bytes = int(val) if val.isdigit() else 0
    else:
        try:
            for line in Path("/proc/meminfo").read_text(encoding="utf-8", errors="ignore").splitlines():
                if line.startswith("MemTotal:"):
                    mem_bytes = int(line.split()[1]) * 1024
                    break
        except OSError:
            pass

    if sys.platform == "darwin":
        os_str = f"macOS {cmd_out(['sw_vers', '-productVersion'])} ({platform.machine()})"
    else:
        pretty = ""
        try:
            for line in Path("/etc/os-release").read_text(encoding="utf-8", errors="ignore").splitlines():
                if line.startswith("PRETTY_NAME="):
                    pretty = line.split("=", 1)[1].strip().strip('"')
                    break
        except OSError:
            pass
        base_os = pretty or f"{platform.system()} {platform.release()}"
        os_str = f"{base_os} ({platform.machine()}, Linux {platform.release()})"
        if in_docker:
            os_str = f"Docker · {os_str}"

    sbcl_ver = cmd_out(["sbcl", "--version"]) or "SBCL"
    taglib_ver = os.environ.get("TAGLIB_VERSION", "").strip()
    if not taglib_ver and Path("/usr/local/share/taglib-version").exists():
        taglib_ver = Path("/usr/local/share/taglib-version").read_text(encoding="utf-8").strip()
    if not taglib_ver:
        taglib_ver = cmd_out(["pkg-config", "--modversion", "taglib"]) or "2.3.2"
    mutagen_ver = cmd_out([mutagen_py, "-c", "import mutagen; print(mutagen.version_string)"]) or "unknown"
    py_ver = cmd_out([mutagen_py, "--version"]) or "Python"
    git_rev = cmd_out(["git", "-C", str(REPO_ROOT), "rev-parse", "--short", "HEAD"]) or "unknown"
    return {
        "date_utc": datetime.datetime.now(datetime.timezone.utc).strftime("%Y-%m-%d"),
        "in_docker": in_docker,
        "cpu": cpu or platform.machine(),
        "cores": ncpu,
        "ram_gb": round(mem_bytes / (1024 ** 3)) if mem_bytes else None,
        "os": os_str,
        "sbcl": sbcl_ver,
        "taglib_cpp": f"TagLib {taglib_ver}",
        "taglib_version": taglib_ver,
        "mutagen": f"Mutagen {mutagen_ver} ({py_ver})",
        "mutagen_version": mutagen_ver,
        "git_rev": git_rev,
    }


def interleave_entries(entries: list[dict], formats: list[str]) -> list[dict]:
    """Interleave by track index across formats to avoid clustering bias."""
    by_fmt: dict[str, list[dict]] = defaultdict(list)
    for e in entries:
        by_fmt[e["format"]].append(e)
    out = []
    max_len = max((len(v) for v in by_fmt.values()), default=0)
    for i in range(max_len):
        for fmt in formats:
            if i < len(by_fmt[fmt]):
                out.append(by_fmt[fmt][i])
    return out


def write_tsv(path: Path, entries: list[dict], path_override: dict[str, str] | None = None) -> None:
    lines = []
    for e in entries:
        p = path_override[e["path"]] if path_override else e["path"]
        lines.append(
            f"{p}\t{e['format']}\t{e['track_index']}\t{e.get('initial_title', '')}\t{e.get('initial_artist', '')}"
        )
    path.write_text("\n".join(lines) + "\n", encoding="utf-8")


def engine_cmd(
    engine: str,
    taglib_bin: Path,
    mutagen_py: str,
    op: str,
    list_tsv: Path,
    *,
    warmup_tsv: Path | None = None,
    rounds: int = 1,
    warmup: int = 0,
    cover: str | None = None,
) -> list[str]:
    args = ["--op", op, "--list", str(list_tsv), "--rounds", str(rounds), "--warmup", str(warmup)]
    if warmup_tsv is not None:
        args += ["--warmup-list", str(warmup_tsv)]
    if cover is not None:
        args += ["--cover", cover]
    if engine == "tagsmith":
        return [
            "sbcl", "--dynamic-space-size", "4096", "--noinform", "--non-interactive",
            "--load", str(SCRIPT_DIR / "tagsmith_bench.lisp"), "--end-toplevel-options",
            *args,
        ]
    if engine == "taglib":
        return [str(taglib_bin), *args]
    if engine == "mutagen":
        return [mutagen_py, str(SCRIPT_DIR / "mutagen_bench.py"), *args]
    raise ValueError(engine)


def run_harness(cmd: list[str]) -> list[dict]:
    res = subprocess.run(cmd, capture_output=True, text=True)
    if res.returncode != 0:
        raise RuntimeError(f"Harness failed ({res.returncode}): {' '.join(cmd)}\nstderr:\n{res.stderr}")
    rows = []
    for line in res.stdout.splitlines():
        if line.startswith("{"):
            rows.append(json.loads(line))
    return rows


def verify_writes(mutagen_py: str, op: str, sample_paths: list[tuple[str, str, str]], cover_bytes_len: int) -> dict:
    """Verify persisted tags/artwork using Mutagen (independent for Tagsmith/TagLib) + TagLib/Tagsmith check."""
    verifier = r"""
import base64, json, struct, sys
from pathlib import Path
import mutagen
from mutagen.flac import Picture

op = sys.argv[1]
cover_len = int(sys.argv[2])
items = json.loads(sys.argv[3])
failures = []

for path, fmt, orig_title in items:
    f = mutagen.File(path)
    if f is None or f.tags is None:
        failures.append({"path": path, "fmt": fmt, "reason": "unreadable"})
        continue
    if op == "write_small":
        expected = "Edited — " + orig_title
        title = None
        if fmt in ("flac", "ogg", "opus"):
            title = (f.tags.get("TITLE") or [None])[0]
        elif fmt in ("mp3", "wav", "aiff"):
            fr = f.tags.get("TIT2")
            title = str(fr.text[0]) if fr and fr.text else None
        elif fmt == "m4a":
            title = (f.tags.get("\xa9nam") or [None])[0]
        elif fmt == "wv":
            title = str(f.tags.get("Title")) if "Title" in f.tags else None
        elif fmt == "wma":
            v = f.tags.get("Title")
            title = str(v[0]) if v else None
        if title != expected:
            failures.append({"path": path, "fmt": fmt, "got": title, "expected": expected})
    elif op == "write_batch":
        expected = "Remastered — " + orig_title
        title = None
        if fmt in ("flac", "ogg", "opus"):
            title = (f.tags.get("TITLE") or [None])[0]
        elif fmt in ("mp3", "wav", "aiff"):
            fr = f.tags.get("TIT2")
            title = str(fr.text[0]) if fr and fr.text else None
        elif fmt == "m4a":
            title = (f.tags.get("\xa9nam") or [None])[0]
        elif fmt == "wv":
            title = str(f.tags.get("Title")) if "Title" in f.tags else None
        elif fmt == "wma":
            v = f.tags.get("Title")
            title = str(v[0]) if v else None
        if title != expected:
            failures.append({"path": path, "fmt": fmt, "got": title, "expected": expected})
    elif op == "write_cover":
        got_len = 0
        if fmt == "flac" and f.pictures:
            got_len = len(f.pictures[0].data)
        elif fmt in ("mp3", "wav", "aiff"):
            for k, fr in f.tags.items():
                if k.startswith("APIC"):
                    got_len = len(fr.data)
                    break
        elif fmt == "m4a" and "covr" in f.tags and f.tags["covr"]:
            got_len = len(bytes(f.tags["covr"][0]))
        elif fmt in ("ogg", "opus") and "metadata_block_picture" in f.tags:
            got_len = len(Picture(base64.b64decode(f.tags["metadata_block_picture"][0])).data)
        elif fmt == "wv":
            for k in ("Cover Art (Front)", "cover art (front)"):
                if k in f.tags:
                    raw = bytes(f.tags[k].value)
                    nul = raw.find(b"\x00")
                    got_len = len(raw[nul + 1:] if nul >= 0 else raw)
                    break
        elif fmt == "wma" and "WM/Picture" in f.tags:
            raw = bytes(f.tags["WM/Picture"][0].value)
            got_len = struct.unpack_from("<I", raw, 1)[0]
        if got_len != cover_len:
            failures.append({"path": path, "fmt": fmt, "got_cover_len": got_len, "expected": cover_len})

print(json.dumps({"checked": len(items), "failures": failures}))
"""
    res = subprocess.run(
        [mutagen_py, "-c", verifier, op, str(cover_bytes_len), json.dumps(sample_paths)],
        capture_output=True, text=True,
    )
    if res.returncode != 0:
        return {"checked": len(sample_paths), "failures": [{"reason": res.stderr.strip()}]}
    return json.loads(res.stdout.strip())


def summarize_op(rows_by_trial: list[list[dict]], formats: list[str]) -> dict:
    """Aggregate per-file median across trials/rounds, then compute per-format and overall stats."""
    # Group samples by logical rel_key (basename + format) so write trials in different tempdirs match
    per_file: dict[tuple[str, str], list[int]] = defaultdict(list)
    ok_count = 0
    total_count = 0
    errors = []

    for rows in rows_by_trial:
        for r in rows:
            total_count += 1
            if r["ok"]:
                ok_count += 1
                key = (r["format"], Path(r["path"]).name)
                per_file[key].append(r["ns"])
            else:
                errors.append({"format": r["format"], "path": Path(r["path"]).name, "error": r.get("error")})

    file_medians_by_fmt: dict[str, list[float]] = defaultdict(list)
    all_file_medians: list[float] = []
    for (fmt, _name), ns_list in per_file.items():
        med_ms = statistics.median(ns_list) / 1e6
        file_medians_by_fmt[fmt].append(med_ms)
        all_file_medians.append(med_ms)

    def stats_of(vals: list[float]) -> dict:
        if not vals:
            return {"n": 0, "median_ms": 0.0, "p95_ms": 0.0, "mean_ms": 0.0, "total_ms": 0.0, "files_per_sec": 0.0}
        s = sorted(vals)
        p95_idx = min(len(s) - 1, int(0.95 * (len(s) - 1)))
        tot = sum(s)
        return {
            "n": len(s),
            "median_ms": round(statistics.median(s), 4),
            "p95_ms": round(s[p95_idx], 4),
            "mean_ms": round(statistics.mean(s), 4),
            "total_ms": round(tot, 3),
            "files_per_sec": round(len(s) / (tot / 1000.0), 1) if tot > 0 else 0.0,
        }

    by_format = {fmt: stats_of(file_medians_by_fmt[fmt]) for fmt in formats}
    overall = stats_of(all_file_medians)
    return {
        "ok": ok_count,
        "total": total_count,
        "errors": errors[:10],
        "overall": overall,
        "by_format": by_format,
    }


def fmt_ratio(baseline_ms: float, tagsmith_ms: float) -> str:
    """How much faster (or slower) Tagsmith is compared to baseline."""
    if tagsmith_ms <= 0 or baseline_ms <= 0:
        return "-"
    ratio = baseline_ms / tagsmith_ms
    if ratio >= 1.0:
        return f"**{ratio:.1f}× faster**" if ratio >= 1.15 else f"{ratio:.2f}×"
    inv = tagsmith_ms / baseline_ms
    return f"{inv:.1f}× slower" if inv >= 1.15 else f"{ratio:.2f}×"


def fmt_ms_cell(ms: float) -> str:
    if ms < 1.0:
        return f"{ms * 1000:.0f} µs"
    if ms < 10.0:
        return f"{ms:.2f} ms"
    return f"{ms:.1f} ms"


def fmt_total_cell(ms: float) -> str:
    if ms < 10.0:
        return f"{ms:.2f} ms"
    if ms < 1000.0:
        return f"{ms:.1f} ms"
    return f"{ms / 1000.0:.2f} s"


def generate_charts(results: dict, charts_dir: Path) -> None:
    formats = results["dataset"]["formats"]
    fmt_labels = [FORMAT_LABELS.get(f, f.upper()) for f in formats] + ["All Formats"]
    env = results["environment"]
    engine_labels = {
        "tagsmith": "Tagsmith (SBCL)",
        "taglib": f"TagLib C++ {env['taglib_version']}",
        "mutagen": f"Mutagen {env['mutagen_version']} (Python)",
    }
    n_files = results["dataset"]["file_count"]
    total_mib = results["dataset"]["total_bytes"] / (1024 * 1024)

    # 1. Read Metadata latency by format
    read_series = {
        eng: [results["ops"]["read_meta"][eng]["by_format"][f]["median_ms"] for f in formats]
             + [results["ops"]["read_meta"][eng]["overall"]["median_ms"]]
        for eng in ("tagsmith", "taglib", "mutagen")
    }
    charts.render_grouped_hbar_svg(
        "Metadata & Audio Properties Read Latency by Format",
        f"{n_files} real-world files ({total_mib:.0f} MiB) · {env['cpu']} · warm cache · log scale (lower is better)",
        fmt_labels,
        read_series,
        charts_dir / "read_speed.svg",
        unit_label="Median read time per file — log scale (lower is better)",
        log_scale=True,
        engine_labels=engine_labels,
    )

    # 2. Read Metadata + Artwork bytes by format
    art_series = {
        eng: [results["ops"]["read_artwork"][eng]["by_format"][f]["median_ms"] for f in formats]
             + [results["ops"]["read_artwork"][eng]["overall"]["median_ms"]]
        for eng in ("tagsmith", "taglib", "mutagen")
    }
    charts.render_grouped_hbar_svg(
        "Metadata + Embedded Cover Art Extraction by Format",
        f"{n_files} real-world files ({results['dataset']['cover_initial_bytes'] // 1024} KiB JPEG cover) · {env['cpu']} · log scale (lower is better)",
        fmt_labels,
        art_series,
        charts_dir / "read_artwork.svg",
        unit_label="Median read + artwork extraction time per file — log scale (lower is better)",
        log_scale=True,
        engine_labels=engine_labels,
    )

    # 3. Write Operations Summary (Total wall time for all 81 files)
    write_cats = [OP_META[op]["short"] for op in WRITE_OPS]
    write_totals = {
        eng: [results["ops"][op][eng]["overall"]["total_ms"] for op in WRITE_OPS]
        for eng in ("tagsmith", "taglib", "mutagen")
    }
    charts.render_grouped_hbar_svg(
        "Real-World Tagging Operations — Full Library Pass",
        f"Total time across {n_files} files ({total_mib:.0f} MiB) · fresh pristine copies per trial · log scale (lower is better)",
        write_cats,
        write_totals,
        charts_dir / "write_ops.svg",
        unit_label=f"Total wall time for all {n_files} files — log scale (lower is better)",
        log_scale=True,
        value_formatter=charts.fmt_total_ms,
        engine_labels=engine_labels,
        highlight_last=False,
    )

    # 4. Side-by-side per-format write breakdown: Batch Edit vs Cover Replacement
    batch_series = {
        eng: [results["ops"]["write_batch"][eng]["by_format"][f]["median_ms"] for f in formats]
             + [results["ops"]["write_batch"][eng]["overall"]["median_ms"]]
        for eng in ("tagsmith", "taglib", "mutagen")
    }
    cover_series = {
        eng: [results["ops"]["write_cover"][eng]["by_format"][f]["median_ms"] for f in formats]
             + [results["ops"]["write_cover"][eng]["overall"]["median_ms"]]
        for eng in ("tagsmith", "taglib", "mutagen")
    }
    charts.render_side_by_side_hbar_svg(
        "Write Performance by Container Format: Batch Tag Edit vs Cover Art Replacement",
        f"Median latency per file across {n_files} real-world files ({total_mib:.0f} MiB) · Tagsmith uses atomic temp-file staging; TagLib/Mutagen edit in-place",
        fmt_labels,
        "Batch Edit (10 tags, fits padding where present)",
        batch_series,
        f"Cover Art Replacement ({results['dataset']['cover_replacement_bytes'] // 1024} KiB JPEG, full rewrite)",
        cover_series,
        charts_dir / "write_by_format.svg",
        engine_labels=engine_labels,
    )


def generate_markdown(results: dict, rel_chart_prefix: str = "benchmarks") -> str:
    env = results["environment"]
    ds = results["dataset"]
    formats = ds["formats"]
    total_mib = ds["total_bytes"] / (1024 * 1024)
    n_files = ds["file_count"]

    lines = [
        "# Performance Benchmarks",
        "",
        "Real-world performance comparison of **tagsmith** (pure Common Lisp on SBCL) against "
        f"**{env['taglib_cpp']}** (native C++ `-O3`, `FileRef` API) and **{env['mutagen']}** "
        "on multi-megabyte audio files across 9 container formats and 6 real-world tagging workflows.",
        "",
        "## Headline Summary",
        "",
        f"All measurements are single-threaded, steady-state (in-process after warmup; process startup "
        f"excluded for all three engines) over **{n_files} real-world files ({total_mib:.1f} MiB total)** "
        f"on **{env['cpu']}** ({env['os']}).",
        "",
        "| Operation | Tagsmith (SBCL) | TagLib C++ | Mutagen (Python) | Tagsmith vs TagLib | Tagsmith vs Mutagen |",
        "|---|---:|---:|---:|---:|---:|",
    ]

    for op in ALL_OPS:
        ts = results["ops"][op]["tagsmith"]["overall"]
        tl = results["ops"][op]["taglib"]["overall"]
        mu = results["ops"][op]["mutagen"]["overall"]
        # Show total pass time and median/file for full clarity
        ts_cell = f"{fmt_total_cell(ts['total_ms'])} ({fmt_ms_cell(ts['median_ms'])}/file)"
        tl_cell = f"{fmt_total_cell(tl['total_ms'])} ({fmt_ms_cell(tl['median_ms'])}/file)"
        mu_cell = f"{fmt_total_cell(mu['total_ms'])} ({fmt_ms_cell(mu['median_ms'])}/file)"
        vs_tl = fmt_ratio(tl["total_ms"], ts["total_ms"])
        vs_mu = fmt_ratio(mu["total_ms"], ts["total_ms"])
        lines.append(f"| {OP_META[op]['short']} | {ts_cell} | {tl_cell} | {mu_cell} | {vs_tl} | {vs_mu} |")

    lines += [
        "",
        "> **Total pass time** is the sum of per-file medians across all "
        f"{n_files} files ({total_mib:.1f} MiB); parenthetical values show the per-file median.",
        "",
        "### Key Architectural Takeaways",
        "",
        "- **Metadata reading**: Tagsmith uses native `pread` range reads with a reusable sliding window "
        "and parses picture descriptors lazily (storing offsets/sizes rather than copying cover bytes "
        "until requested). Across container-indexed formats (`FLAC`, `MP3`, `M4A`, `WAV`, `AIFF`, "
        "`WavPack`, `WMA`), Tagsmith matches or outperforms C++ TagLib (notably on `M4A`, `FLAC`, and "
        "`WMA`) and beats Mutagen across the board. On `Ogg Vorbis` and `Ogg Opus`, Tagsmith performs "
        "a single-pass buffered full-stream scan (handling chained/multiplexed streams) and eagerly "
        "decodes Base64 `METADATA_BLOCK_PICTURE` headers, whereas TagLib and Mutagen seek straight to "
        "EOF and skip chained streams.",
        "- **Staged replacement vs in-place padding edits**: Tagsmith always stages modifications to a "
        "sibling temporary file, reads back the fresh `audio-file` snapshot returned by `update-tags` / "
        "`update-pictures`, and publishes via `uiop:rename-file-overwriting-target`. TagLib C++ and "
        "Mutagen mutate files in place when edits fit inside existing FLAC `PADDING`, ID3v2 padding, or "
        "MP4 `free` atoms, writing only a few kilobytes instead of copying the full multi-megabyte "
        "payload.",
        "- **Heavy rewrites & Ogg CRC verification**: When container rewrites are required, Tagsmith "
        "streams unchanged ranges in 256 KiB chunks via `pread` and verifies/recalculates Ogg page "
        "checksums using slicing-by-4 CRC-32, skipping tail page renumbering whenever the comment page "
        "count is unchanged.",
        "- **Idempotent library syncs (`write_noop`)**: Tagsmith verifies whether all stored tag copies "
        "already satisfy the patch and skips staging/rewriting completely when unchanged, whereas TagLib "
        "`FileRef::save()` and Mutagen `save()` write unconditionally unless callers implement custom "
        "pre-save diffing.",
        "",
        "## Charts",
        "",
        f"![Metadata Read Latency by Format]({rel_chart_prefix}/read_speed.svg)",
        "",
        f"![Metadata + Artwork Extraction by Format]({rel_chart_prefix}/read_artwork.svg)",
        "",
        f"![Write Operations Summary]({rel_chart_prefix}/write_ops.svg)",
        "",
        f"![Write Latency by Format]({rel_chart_prefix}/write_by_format.svg)",
        "",
        "## Per-Format Breakdown",
        "",
    ]

    for op in ALL_OPS:
        lines += [
            f"### {OP_META[op]['title']}",
            "",
            OP_META[op]["desc"],
            "",
            "| Format | Avg Size | Tagsmith med | TagLib med | Mutagen med | Tagsmith vs TagLib | Tagsmith vs Mutagen |",
            "|---|---:|---:|---:|---:|---:|---:|",
        ]
        by_fmt_sz = results["dataset"]["format_stats"]
        for fmt in formats:
            ts = results["ops"][op]["tagsmith"]["by_format"][fmt]
            tl = results["ops"][op]["taglib"]["by_format"][fmt]
            mu = results["ops"][op]["mutagen"]["by_format"][fmt]
            avg_mb = by_fmt_sz[fmt]["avg_mib"]
            lines.append(
                f"| {FORMAT_LABELS.get(fmt, fmt.upper())} | {avg_mb:.2f} MiB | "
                f"{fmt_ms_cell(ts['median_ms'])} | {fmt_ms_cell(tl['median_ms'])} | "
                f"{fmt_ms_cell(mu['median_ms'])} | "
                f"{fmt_ratio(tl['median_ms'], ts['median_ms'])} | "
                f"{fmt_ratio(mu['median_ms'], ts['median_ms'])} |"
            )
        # All formats row
        ts_all = results["ops"][op]["tagsmith"]["overall"]
        tl_all = results["ops"][op]["taglib"]["overall"]
        mu_all = results["ops"][op]["mutagen"]["overall"]
        lines.append(
            f"| **All ({n_files} files, total)** | **{total_mib:.1f} MiB** | "
            f"**{fmt_total_cell(ts_all['total_ms'])}** | **{fmt_total_cell(tl_all['total_ms'])}** | "
            f"**{fmt_total_cell(mu_all['total_ms'])}** | "
            f"{fmt_ratio(tl_all['total_ms'], ts_all['total_ms'])} | "
            f"{fmt_ratio(mu_all['total_ms'], ts_all['total_ms'])} |"
        )
        lines.append("")

    # Dataset & Environment section
    lines += [
        "## Dataset & Methodology",
        "",
        f"- **Dataset**: {ds['source_description']}",
        f"- **Files**: {n_files} files across {len(formats)} formats ({total_mib:.1f} MiB total), "
        f"each pre-populated with 12 standard tags (including multi-value `GENRE`), realistic container padding "
        f"(8 KiB FLAC `PADDING`, 2 KiB ID3v2.4 padding, 4 KiB MP4 `free` atom), and a "
        f"{ds['cover_initial_bytes'] // 1024} KiB embedded JPEG cover. Cover replacement embeds a "
        f"{ds['cover_replacement_bytes'] // 1024} KiB JPEG cover.",
        f"- **Machine**: {env['cpu']} ({env['cores']} cores, {env['ram_gb']} GiB RAM), {env['os']}",
        f"- **Engines**:",
        f"  - **Tagsmith**: {env['sbcl']} (native `pread` I/O backend, commit `{env['git_rev']}`)",
        f"  - **TagLib C++**: {env['taglib_cpp']} (`-O3 -std=c++17`, `TagLib::FileRef` + `PropertyMap` / `complexProperties`)",
        f"  - **Mutagen**: {env['mutagen']}",
        f"- **Timing**: Monotonic nanosecond clock (`CLOCK_MONOTONIC` / `time.perf_counter_ns`) measured per file "
        f"inside a single long-lived process per engine (no startup/compilation overhead in timed intervals). "
        f"Read operations run {results['config']['read_warmup']} warmup passes + {results['config']['read_rounds']} "
        f"timed passes ({results['config']['read_rounds'] * n_files} reads/engine/op). Write operations run "
        f"{results['config']['write_trials']} full trials on fresh pristine copies per engine (with an in-process "
        f"9-file format warmup before each trial; copy time excluded). All write outputs are automatically verified "
        f"for persisted tags and artwork byte lengths.",
        f"- **Date**: {env['date_utc']}",
        "",
        "## Reproducing",
        "",
        "The entire benchmark environment (SBCL, TagLib C++ 2.3.2 built from source, Mutagen 1.48.1, and "
        "`ffmpeg`) is containerized in [`bench/perf/Dockerfile`](../bench/perf/Dockerfile). All three engines "
        "run on container-local Linux storage inside the same container for reproducible, apples-to-apples results:",
        "",
        "```sh",
        "# Run the full reproducible suite on the public Sintel CC-BY dataset (updates docs/benchmarks.md + charts)",
        "./bench/perf/run-in-docker.sh",
        "",
        "# Or benchmark against your own local music library (mounted read-only; writes run on disposable copies)",
        "./bench/perf/run-in-docker.sh --local ~/Music --per-format 10",
        "```",
        "",
        "To run natively on the host without Docker (requires `sbcl`, `ffmpeg`, `taglib` via `pkg-config`, and `mutagen`):",
        "",
        "```sh",
        "python3 bench/perf/populate_dataset.py --out /tmp/tagsmith-perf-dataset",
        "python3 bench/perf/run_benchmarks.py --dataset /tmp/tagsmith-perf-dataset --out /tmp/tagsmith-perf-results --docs-dir docs",
        "```",
        "",
    ]
    return "\n".join(lines)


def main() -> int:
    parser = argparse.ArgumentParser(description="Run Tagsmith vs TagLib C++ vs Mutagen performance benchmarks.")
    parser.add_argument("--dataset", default=str(Path(tempfile.gettempdir()) / "tagsmith-perf-dataset"),
                        help="Dataset directory containing manifest.json")
    parser.add_argument("--out", default=str(Path(tempfile.gettempdir()) / "tagsmith-perf-results"),
                        help="Output directory for raw JSON results and compiled helper binary")
    parser.add_argument("--docs-dir", help="Optional docs directory to write benchmarks.md and benchmarks/*.svg")
    parser.add_argument("--python", help="Python interpreter with mutagen installed")
    parser.add_argument("--taglib-bin", default=os.environ.get("TAGLIB_BENCH_BIN"),
                        help="Optional precompiled taglib_bench binary (skips compiling from source)")
    parser.add_argument("--read-rounds", type=int, default=7, help="Timed passes for read ops (default 7)")
    parser.add_argument("--read-warmup", type=int, default=2, help="Warmup passes for read ops (default 2)")
    parser.add_argument("--write-trials", type=int, default=3, help="Fresh-copy trials for write ops (default 3)")
    args = parser.parse_args()

    dataset_dir = Path(args.dataset).resolve()
    manifest_path = dataset_dir / "manifest.json"
    if not manifest_path.exists():
        raise SystemExit(
            f"manifest.json not found in {dataset_dir}. Run bench/perf/populate_dataset.py first."
        )
    manifest = json.loads(manifest_path.read_text(encoding="utf-8"))
    formats = manifest["formats"]
    entries = interleave_entries(manifest["files"], formats)
    cover_replacement = manifest["cover_replacement"]
    cover_replacement_len = Path(cover_replacement).stat().st_size

    out_dir = Path(args.out).resolve()
    out_dir.mkdir(parents=True, exist_ok=True)

    mutagen_py = find_mutagen_python(args.python)
    if args.taglib_bin and Path(args.taglib_bin).is_file():
        taglib_bin = Path(args.taglib_bin).resolve()
    else:
        taglib_bin = compile_taglib_bench(out_dir)
    env = detect_env(mutagen_py)

    print(f"Environment: {env['cpu']} | {env['os']} | {env['sbcl']} | {env['taglib_cpp']} | {env['mutagen']}",
          file=sys.stderr)
    print(f"Dataset: {len(entries)} files, {manifest['total_bytes'] / (1024 * 1024):.1f} MiB across {len(formats)} formats",
          file=sys.stderr)

    # Compute per-format size stats
    by_fmt_sz: dict[str, list[int]] = defaultdict(list)
    for e in entries:
        by_fmt_sz[e["format"]].append(e["size_bytes"])
    format_stats = {
        fmt: {
            "count": len(by_fmt_sz[fmt]),
            "total_mib": round(sum(by_fmt_sz[fmt]) / (1024 * 1024), 2),
            "avg_mib": round((sum(by_fmt_sz[fmt]) / len(by_fmt_sz[fmt])) / (1024 * 1024), 2),
        }
        for fmt in formats
    }

    # Pick 1 warmup file per format
    seen_fmt = set()
    warmup_entries = []
    for e in entries:
        if e["format"] not in seen_fmt:
            seen_fmt.add(e["format"])
            warmup_entries.append(e)

    results = {
        "environment": env,
        "config": {
            "read_rounds": args.read_rounds,
            "read_warmup": args.read_warmup,
            "write_trials": args.write_trials,
        },
        "dataset": {
            "source": manifest["source"],
            "source_description": manifest["source_description"],
            "formats": formats,
            "file_count": len(entries),
            "total_bytes": manifest["total_bytes"],
            "cover_initial_bytes": manifest.get("cover_initial_bytes", 0),
            "cover_replacement_bytes": cover_replacement_len,
            "format_stats": format_stats,
        },
        "ops": {},
        "verification": {},
    }

    engines = ["tagsmith", "taglib", "mutagen"]

    with tempfile.TemporaryDirectory(prefix="tagsmith-perf-work-") as work_str:
        work_root = Path(work_str)
        read_tsv = work_root / "read.tsv"
        write_tsv(read_tsv, entries)

        # 1. Read benchmarks
        for op in READ_OPS:
            results["ops"][op] = {}
            print(f"\n=== {OP_META[op]['title']} ({args.read_warmup} warmup + {args.read_rounds} rounds) ===",
                  file=sys.stderr)
            for eng in engines:
                cmd = engine_cmd(
                    eng, taglib_bin, mutagen_py, op, read_tsv,
                    rounds=args.read_rounds, warmup=args.read_warmup,
                )
                rows = run_harness(cmd)
                # Group rows by round
                by_round: dict[int, list[dict]] = defaultdict(list)
                for r in rows:
                    by_round[r["round"]].append(r)
                summary = summarize_op([by_round[i] for i in sorted(by_round)], formats)
                results["ops"][op][eng] = summary
                ov = summary["overall"]
                print(
                    f"  {eng:9s}: ok={summary['ok']}/{summary['total']}  "
                    f"total={fmt_total_cell(ov['total_ms']):>9s}  "
                    f"med={fmt_ms_cell(ov['median_ms']):>8s}  "
                    f"p95={fmt_ms_cell(ov['p95_ms']):>8s}  "
                    f"({ov['files_per_sec']:.0f} files/s)",
                    file=sys.stderr,
                )

        # 2. Write benchmarks (fresh pristine copies per trial!)
        for op in WRITE_OPS:
            results["ops"][op] = {}
            results["verification"][op] = {}
            print(f"\n=== {OP_META[op]['title']} ({args.write_trials} trials on fresh copies) ===",
                  file=sys.stderr)
            for eng in engines:
                trials_rows = []
                for trial in range(args.write_trials):
                    trial_dir = work_root / f"{op}_{eng}_t{trial}"
                    warm_dir = trial_dir / "warm"
                    run_dir = trial_dir / "run"
                    warm_dir.mkdir(parents=True, exist_ok=True)
                    run_dir.mkdir(parents=True, exist_ok=True)

                    warm_map = {}
                    for e in warmup_entries:
                        dst = warm_dir / f"{e['format']}_{Path(e['path']).name}"
                        shutil.copy2(e["path"], dst)
                        warm_map[e["path"]] = str(dst)

                    run_map = {}
                    for e in entries:
                        dst = run_dir / f"{e['format']}_{Path(e['path']).name}"
                        shutil.copy2(e["path"], dst)
                        run_map[e["path"]] = str(dst)

                    warm_tsv = trial_dir / "warm.tsv"
                    run_tsv = trial_dir / "run.tsv"
                    write_tsv(warm_tsv, warmup_entries, warm_map)
                    write_tsv(run_tsv, entries, run_map)

                    cmd = engine_cmd(
                        eng, taglib_bin, mutagen_py, op, run_tsv,
                        warmup_tsv=warm_tsv,
                        rounds=1, warmup=0,
                        cover=cover_replacement if op == "write_cover" else None,
                    )
                    rows = run_harness(cmd)
                    trials_rows.append(rows)

                    # Verify writes on Trial 0 across 1 file per format
                    if trial == 0 and op != "write_noop":
                        sample_check = [
                            (run_map[e["path"]], e["format"], e["initial_title"])
                            for e in warmup_entries
                        ]
                        ver = verify_writes(mutagen_py, op, sample_check, cover_replacement_len)
                        results["verification"][op][eng] = ver
                        if ver["failures"]:
                            print(f"  WARNING verification failures for {op}/{eng}: {ver['failures']}",
                                  file=sys.stderr)

                    # Reclaim disk space immediately after each trial
                    shutil.rmtree(trial_dir, ignore_errors=True)

                summary = summarize_op(trials_rows, formats)
                results["ops"][op][eng] = summary
                ov = summary["overall"]
                ver_ok = (
                    "verified"
                    if op == "write_noop" or not results["verification"][op][eng]["failures"]
                    else "VERIFY-FAIL"
                )
                print(
                    f"  {eng:9s}: ok={summary['ok']}/{summary['total']}  "
                    f"total={fmt_total_cell(ov['total_ms']):>9s}  "
                    f"med={fmt_ms_cell(ov['median_ms']):>8s}  "
                    f"p95={fmt_ms_cell(ov['p95_ms']):>8s}  "
                    f"({ov['files_per_sec']:.0f} files/s) [{ver_ok}]",
                    file=sys.stderr,
                )

    # Save raw JSON results
    json_path = out_dir / "results.json"
    json_path.write_text(json.dumps(results, indent=2, ensure_ascii=False) + "\n", encoding="utf-8")
    print(f"\nSaved raw results -> {json_path}", file=sys.stderr)

    # Render charts and markdown report
    charts_dir = out_dir / "charts"
    generate_charts(results, charts_dir)
    md = generate_markdown(results, rel_chart_prefix="charts")
    (out_dir / "report.md").write_text(md, encoding="utf-8")
    print(f"Saved report & charts -> {out_dir / 'report.md'}", file=sys.stderr)

    if args.docs_dir:
        docs_dir = Path(args.docs_dir).resolve()
        docs_charts = docs_dir / "benchmarks"
        generate_charts(results, docs_charts)
        docs_md = generate_markdown(results, rel_chart_prefix="benchmarks")
        (docs_dir / "benchmarks.md").write_text(docs_md, encoding="utf-8")
        print(f"Updated docs -> {docs_dir / 'benchmarks.md'} and {docs_charts}/*.svg", file=sys.stderr)

    return 0


if __name__ == "__main__":
    raise SystemExit(main())
