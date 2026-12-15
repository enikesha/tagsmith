#!/usr/bin/env python3
"""Opt-in verification runner against public audio-metadata test suites.

Shallow-clones (with sparse checkout) external public test corpora into a cache
directory outside the repository, then validates this library's reader and
writer against them on disposable copies. This is an opt-in verification step,
not part of ordinary ASDF tests or a commit/push gate.
"""

from __future__ import annotations

import argparse
from collections import Counter, defaultdict
from concurrent.futures import ThreadPoolExecutor, as_completed
from dataclasses import dataclass
import datetime
import hashlib
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
import tempfile
import time

REPO = Path(__file__).resolve().parents[1]
DEFAULT_CACHE = Path(tempfile.gettempdir()) / "tagsmith-public-corpora"
DEFAULT_RUNS = Path(tempfile.gettempdir()) / "tagsmith-public-corpus-runs"
TAGLIB_DOCKER_IMAGE = os.environ.get("TAGLIB_DOCKER_IMAGE", "taglib-reference:2.3.2")

# Standard tags compared against TagLib C++ when available (matching bench/compare.py).
COMPARE_TAGS = (
    "TITLE",
    "ARTIST",
    "ALBUM",
    "ALBUMARTIST",
    "DATE",
    "GENRE",
    "TRACKNUMBER",
    "DISCNUMBER",
)
LOSSLESS_CODECS = {"flac", "alac", "pcm", "wavpack", "ape", "dsd", "tta", "truehd", "mlp"}
SUPPORTED_EXTENSIONS = {
    ".mp3", ".mp2", ".mp1", ".flac", ".m4a", ".mp4", ".m4b", ".m4p",
    ".ogg", ".oga", ".opus", ".spx", ".wav", ".aiff", ".aif", ".aifc",
    ".wma", ".asf", ".wv", ".ape", ".mpc", ".dsf", ".dff",
    ".aac", ".tta", ".mka", ".mkv", ".webm", ".caf",
}
SKIP_EXTENSIONS = {
    ".md", ".rst", ".txt", ".py", ".pyc", ".rs", ".c", ".cc", ".cpp", ".h",
    ".hpp", ".java", ".cs", ".js", ".ts", ".cjs", ".mjs", ".lisp", ".asd",
    ".json", ".jsonl", ".yml", ".yaml", ".toml", ".xml", ".html", ".css",
    ".cmake", ".sh", ".bat", ".ps1", ".Makefile", ".gitignore", ".gitattributes",
    ".png", ".jpg", ".jpeg", ".gif", ".bmp", ".webp", ".svg", ".ico", ".pdf",
    ".cue", ".m3u", ".m3u8", ".pls", ".sfv", ".md5", ".sha256", ".patch", ".diff",
    ".lock", ".csv", ".tsv", ".log", ".LICENSE",
}
SKIP_FILENAMES = {
    "README", "README.md", "LICENSE", "COPYING", "NOTICE", "Makefile",
    "CMakeLists.txt", ".gitignore", ".gitattributes", ".DS_Store",
}
EXPECTED_WRITE_REFUSALS = {"unsupported-tag-update", "malformed-file"}
DEFAULT_WRITE_PATCH = [["TITLE", "Tagsmith Public Corpus Verification"]]


@dataclass(frozen=True)
class SuiteSpec:
    name: str
    url: str
    sparse_paths: tuple[str, ...]
    description: str
    default: bool = False


SUITES: dict[str, SuiteSpec] = {
    "taglib": SuiteSpec(
        name="taglib",
        url="https://github.com/taglib/taglib.git",
        sparse_paths=("tests/data",),
        description="TagLib C++ regression fixtures across all formats",
        default=True,
    ),
    "mutagen": SuiteSpec(
        name="mutagen",
        url="https://github.com/quodlibet/mutagen.git",
        sparse_paths=("tests/data",),
        description="Mutagen Python edge-case and malformed audio fixtures",
        default=True,
    ),
    "flac-rfc9639": SuiteSpec(
        name="flac-rfc9639",
        url="https://github.com/ietf-wg-cellar/flac-test-files.git",
        sparse_paths=("subset", "uncommon", "faulty"),
        description="IETF CELLAR RFC 9639 FLAC conformance and faulty vectors",
        default=True,
    ),
    "lofty": SuiteSpec(
        name="lofty",
        url="https://github.com/Serial-ATA/lofty-rs.git",
        sparse_paths=("lofty/tests/files/assets",),
        description="Lofty Rust test assets across audio formats",
        default=False,
    ),
    "music-metadata": SuiteSpec(
        name="music-metadata",
        url="https://github.com/Borewit/music-metadata.git",
        sparse_paths=("test/samples",),
        description="music-metadata real-world regression corpus (larger download)",
        default=False,
    ),
    "jamp3": SuiteSpec(
        name="jamp3",
        url="https://github.com/ffalt/jamp3-testfiles.git",
        sparse_paths=(),
        description="MP3 and ID3v1/ID3v2 valid and malformed test files",
        default=False,
    ),
}


def sha256_file(path: Path) -> str:
    digest = hashlib.sha256()
    with path.open("rb") as stream:
        for chunk in iter(lambda: stream.read(1 << 20), b""):
            digest.update(chunk)
    return digest.hexdigest()


def lisp_string(value: str) -> str:
    return '"' + value.replace("\\", "\\\\").replace('"', '\\"') + '"'


def run_cmd(command: list[str], *, input_bytes: bytes | None = None,
            env: dict[str, str] | None = None, timeout: int = 600,
            cwd: Path | None = None) -> subprocess.CompletedProcess[bytes]:
    return subprocess.run(
        command,
        input=input_bytes,
        capture_output=True,
        env=env,
        timeout=timeout,
        cwd=str(cwd) if cwd else None,
    )


def git_head_sha(repo_dir: Path) -> str | None:
    result = run_cmd(["git", "-C", str(repo_dir), "rev-parse", "HEAD"], timeout=30)
    if result.returncode == 0:
        return result.stdout.decode("utf-8", errors="replace").strip()
    return None


def clone_or_update_suite(suite: SuiteSpec, cache_dir: Path, *,
                          refresh: bool = False, offline: bool = False) -> tuple[Path, str | None]:
    """Shallow-clone (using sparse checkout when configured) or reuse cached suite."""
    cache_dir.mkdir(parents=True, exist_ok=True)
    target = cache_dir / suite.name

    if (target / ".git").exists():
        if refresh and not offline:
            fetch = run_cmd(["git", "-C", str(target), "fetch", "--depth", "1", "origin"], timeout=300)
            if fetch.returncode != 0:
                raise RuntimeError(f"git fetch failed for {suite.name}: {fetch.stderr.decode(errors='replace')}")
            reset = run_cmd(["git", "-C", str(target), "reset", "--hard", "FETCH_HEAD"], timeout=60)
            if reset.returncode != 0:
                raise RuntimeError(f"git reset failed for {suite.name}: {reset.stderr.decode(errors='replace')}")
        return target, git_head_sha(target)

    if offline:
        raise RuntimeError(f"Suite {suite.name!r} is not cached in {target} and --offline was requested")

    staging = Path(tempfile.mkdtemp(prefix=f".{suite.name}-staging-", dir=str(cache_dir)))
    try:
        if suite.sparse_paths:
            clone = run_cmd(
                ["git", "clone", "--depth", "1", "--filter=blob:none", "--no-checkout", suite.url, str(staging)],
                timeout=300,
            )
            if clone.returncode != 0:
                shutil.rmtree(staging, ignore_errors=True)
                staging.mkdir(parents=True, exist_ok=True)
                clone = run_cmd(
                    ["git", "clone", "--depth", "1", "--no-checkout", suite.url, str(staging)],
                    timeout=300,
                )
            if clone.returncode != 0:
                raise RuntimeError(f"git clone failed for {suite.name}: {clone.stderr.decode(errors='replace')}")

            init = run_cmd(["git", "-C", str(staging), "sparse-checkout", "init", "--cone"], timeout=60)
            if init.returncode != 0:
                raise RuntimeError(f"sparse-checkout init failed for {suite.name}: {init.stderr.decode(errors='replace')}")

            set_paths = run_cmd(
                ["git", "-C", str(staging), "sparse-checkout", "set", *suite.sparse_paths],
                timeout=60,
            )
            if set_paths.returncode != 0:
                raise RuntimeError(f"sparse-checkout set failed for {suite.name}: {set_paths.stderr.decode(errors='replace')}")

            checkout = run_cmd(["git", "-C", str(staging), "checkout"], timeout=300)
            if checkout.returncode != 0:
                raise RuntimeError(f"git checkout failed for {suite.name}: {checkout.stderr.decode(errors='replace')}")
        else:
            clone = run_cmd(["git", "clone", "--depth", "1", suite.url, str(staging)], timeout=300)
            if clone.returncode != 0:
                raise RuntimeError(f"git clone failed for {suite.name}: {clone.stderr.decode(errors='replace')}")

        if target.exists():
            shutil.rmtree(target)
        staging.rename(target)
        return target, git_head_sha(target)
    except Exception:
        shutil.rmtree(staging, ignore_errors=True)
        raise


def discover_files(root: Path, subpaths: tuple[str, ...] = (), *,
                   all_files: bool = False, max_bytes: int | None = 64 * 1024 * 1024,
                   limit: int | None = None) -> list[Path]:
    """Collect candidate test files under ROOT (or its SUBPATHS), skipping .git and symlinks."""
    roots = [root / sub for sub in subpaths] if subpaths else [root]
    found: list[Path] = []
    for base in roots:
        if not base.exists():
            continue
        for dirpath, dirnames, filenames in os.walk(base, followlinks=False):
            dirnames[:] = sorted(d for d in dirnames if d != ".git" and not (Path(dirpath) / d).is_symlink())
            for filename in sorted(filenames):
                if not all_files and filename in SKIP_FILENAMES:
                    continue
                path = Path(dirpath) / filename
                if path.is_symlink() or not path.is_file():
                    continue
                try:
                    str(path).encode("utf-8", errors="strict")
                except UnicodeEncodeError:
                    continue
                if not all_files and path.suffix.lower() in SKIP_EXTENSIONS:
                    continue
                if max_bytes is not None:
                    try:
                        if path.stat().st_size > max_bytes:
                            continue
                    except OSError:
                        continue
                found.append(path.resolve())
                if limit is not None and len(found) >= limit:
                    return found
    return found


def sbcl_env(out_dir: Path, portable: bool) -> dict[str, str]:
    env = dict(os.environ)
    env["XDG_CACHE_HOME"] = str(out_dir / ("cache-streams" if portable else "cache-native"))
    if portable:
        env["TAGSMITH_PORTABLE_IO"] = "1"
    else:
        env.pop("TAGSMITH_PORTABLE_IO", None)
    return env


def run_lisp_read(paths: list[Path], out_dir: Path, *, portable: bool = False) -> dict[str, dict]:
    """Batch-read PATHS with bench/probe-read.lisp and return {path_str: row}."""
    if not paths:
        return {}
    payload = ("\n".join(str(p) for p in paths) + "\n").encode("utf-8")
    result = run_cmd(
        ["sbcl", "--script", str(REPO / "bench/probe-read.lisp")],
        input_bytes=payload,
        env=sbcl_env(out_dir, portable),
        timeout=max(120, len(paths) * 2),
    )
    (out_dir / "lisp-read.log").write_bytes(result.stdout + b"\n--- STDERR ---\n" + result.stderr)
    if result.returncode != 0:
        raise RuntimeError(
            f"Lisp read probe exited with {result.returncode}: "
            f"{result.stderr.decode(errors='replace')[-500:]}"
        )
    rows: dict[str, dict] = {}
    for line in result.stdout.decode("utf-8", errors="replace").splitlines():
        if not line.startswith("{"):
            continue
        row = json.loads(line)
        rows[row["path"]] = row
    return rows


def run_lisp_update_batch(jobs: list[tuple], out_dir: Path, *,
                          log_name: str, portable: bool = False) -> list[dict]:
    """Batch-run (path, patch[, picture_mode]) jobs through bench/probe-update.lisp."""
    if not jobs:
        return []
    lines = []
    for job in jobs:
        if len(job) == 3:
            path, patch, picture_mode = job
        else:
            path, patch = job
            picture_mode = None
        entries = " ".join("(" + " ".join(lisp_string(s) for s in entry) + ")" for entry in patch)
        if picture_mode is not None:
            lines.append("(" + lisp_string(str(path)) + " (" + entries + ") " + lisp_string(picture_mode) + ")")
        else:
            lines.append("(" + lisp_string(str(path)) + " (" + entries + "))")
    payload = ("\n".join(lines) + "\n").encode("utf-8")
    result = run_cmd(
        ["sbcl", "--script", str(REPO / "bench/probe-update.lisp")],
        input_bytes=payload,
        env=sbcl_env(out_dir, portable),
        timeout=max(120, len(jobs) * 5),
    )
    (out_dir / log_name).write_bytes(result.stdout + b"\n--- STDERR ---\n" + result.stderr)
    if result.returncode != 0:
        raise RuntimeError(
            f"Lisp update probe exited with {result.returncode}: "
            f"{result.stderr.decode(errors='replace')[-500:]}"
        )
    rows = []
    for line in result.stdout.decode("utf-8", errors="replace").splitlines():
        if not line.startswith("{"):
            continue
        row = json.loads(line)
        for phase in ("before", "after"):
            if phase in row and isinstance(row[phase], list):
                row[phase] = dict(zip(row[phase][::2], row[phase][1::2]))
            if phase in row and isinstance(row[phase], dict):
                row[phase]["tags"] = row[phase].get("tags") or {}
        rows.append(row)
    if len(rows) != len(jobs):
        raise RuntimeError(f"Expected {len(jobs)} update rows, received {len(rows)}")
    return rows


def docker_image_available(image: str = TAGLIB_DOCKER_IMAGE) -> bool:
    if not shutil.which("docker"):
        return False
    result = run_cmd(["docker", "image", "inspect", image], timeout=15)
    return result.returncode == 0


def run_taglib_cpp_batch(mount_root: Path, paths: list[Path], out_dir: Path,
                         log_name: str, image: str = TAGLIB_DOCKER_IMAGE) -> dict[str, dict]:
    """Batch-read PATHS under MOUNT_ROOT via TagLib C++ Docker reference."""
    if not paths:
        return {}
    rel_map: dict[str, str] = {}
    container_paths: list[str] = []
    for path in paths:
        rel = path.resolve().relative_to(mount_root.resolve())
        cpath = "/corpus/" + rel.as_posix()
        rel_map[cpath] = str(path.resolve())
        container_paths.append(cpath)

    command = [
        "docker", "run", "--rm", "-i", "--network", "none",
        "--entrypoint", "python3",
        "-v", f"{REPO}:/repo:ro",
        "-v", f"{mount_root.resolve()}:/corpus:ro",
        image,
        "/repo/bench/ref/taglib_prebuilt.py",
    ]
    payload = ("\n".join(container_paths) + "\n").encode("utf-8")
    result = run_cmd(command, input_bytes=payload, timeout=max(120, len(paths) * 2))
    (out_dir / log_name).write_bytes(result.stdout + b"\n--- STDERR ---\n" + result.stderr)
    if result.returncode != 0:
        raise RuntimeError(
            f"TagLib C++ batch probe exited with {result.returncode}: "
            f"{result.stderr.decode(errors='replace')[-500:]}"
        )
    rows: dict[str, dict] = {}
    for line in result.stdout.decode("utf-8", errors="replace").splitlines():
        if not line.startswith("{"):
            continue
        row = json.loads(line)
        host_path = rel_map.get(row.get("path", ""), row.get("path", ""))
        row["path"] = host_path
        rows[host_path] = row
    return rows


def fold_ffmpeg_codec(name: str | None) -> str | None:
    if not name:
        return None
    name = name.lower()
    if name.startswith("pcm_"):
        return "pcm"
    if name.startswith("dsd_"):
        return "dsd"
    return {
        "mp3float": "mp3",
        "mp2float": "mp2",
        "mp1float": "mp1",
        "wmav1": "wma1",
        "wmav2": "wma2",
        "wmapro": "wma-pro",
        "wmalossless": "wma-lossless",
        "wmavoice": "wma-voice",
        "musepack7": "musepack",
        "musepack8": "musepack",
    }.get(name, name)


def probe_ffprobe_one(path: Path) -> dict:
    command = [
        "ffprobe", "-v", "error", "-select_streams", "a:0",
        "-show_entries",
        "stream=codec_name,sample_rate,channels,bits_per_raw_sample,bits_per_sample,duration,bit_rate:format=duration,bit_rate",
        "-of", "json", str(path),
    ]
    try:
        result = run_cmd(command, timeout=30)
    except subprocess.TimeoutExpired:
        return {"path": str(path), "ok": False, "error": "timeout"}
    if result.returncode != 0:
        return {"path": str(path), "ok": False, "error": result.stderr.decode(errors="replace").strip()}
    try:
        data = json.loads(result.stdout.decode("utf-8", errors="replace"))
    except json.JSONDecodeError as exc:
        return {"path": str(path), "ok": False, "error": str(exc)}
    streams = data.get("streams") or []
    if not streams:
        return {"path": str(path), "ok": False, "error": "no audio stream"}
    stream = streams[0]
    fmt = data.get("format") or {}

    def as_int(val):
        try:
            n = int(val)
            return n if n > 0 else None
        except (TypeError, ValueError):
            return None

    def as_float(val):
        try:
            f = float(val)
            return f if f > 0 else None
        except (TypeError, ValueError):
            return None

    bits = as_int(stream.get("bits_per_raw_sample")) or as_int(stream.get("bits_per_sample"))
    duration = as_float(stream.get("duration")) or as_float(fmt.get("duration"))
    return {
        "path": str(path),
        "ok": True,
        "codec": fold_ffmpeg_codec(stream.get("codec_name")),
        "sample_rate": as_int(stream.get("sample_rate")),
        "channels": as_int(stream.get("channels")),
        "bits_per_sample": bits,
        "duration": duration,
        "bit_rate": as_int(stream.get("bit_rate")) or as_int(fmt.get("bit_rate")),
    }


def run_ffprobe_batch(paths: list[Path], workers: int) -> dict[str, dict]:
    if not paths:
        return {}
    rows: dict[str, dict] = {}
    with ThreadPoolExecutor(max_workers=max(1, workers)) as pool:
        futures = {pool.submit(probe_ffprobe_one, p): str(p) for p in paths}
        for future in as_completed(futures):
            row = future.result()
            rows[row["path"]] = row
    return rows


def decode_pcm_hash(path: Path) -> dict:
    """Decode first audio stream to pcm_s32le SHA-256 via ffmpeg."""
    command = [
        "ffmpeg", "-v", "error", "-nostdin", "-threads", "1",
        "-i", str(path), "-map", "0:a:0", "-c:a", "pcm_s32le", "-f", "s32le", "-",
    ]
    try:
        result = run_cmd(command, timeout=60)
    except subprocess.TimeoutExpired:
        return {"ok": False, "error": "timeout"}
    if result.returncode != 0 or not result.stdout:
        return {
            "ok": False,
            "returncode": result.returncode,
            "pcm_bytes": len(result.stdout),
            "error": result.stderr.decode(errors="replace").strip(),
        }
    return {
        "ok": True,
        "pcm_bytes": len(result.stdout),
        "sha256": hashlib.sha256(result.stdout).hexdigest(),
    }


def _close(a: float, b: float, rel: float, absolute: float) -> bool:
    return abs(a - b) <= max(absolute, rel * max(abs(a), abs(b)))


def _leading_int(value: str | None) -> int | None:
    match = re.match(r"\s*(\d+)", value or "")
    return int(match.group(1)) if match else None


def _tag_value_summary(value: str) -> str | dict:
    if len(value) <= 256:
        return value
    return {"length": len(value), "sha256": hashlib.sha256(value.encode("utf-8")).hexdigest()}


def _norm_tag(tags: dict | None, key: str):
    values = (tags or {}).get(key)
    if not values:
        return None
    first = values[0] if isinstance(values, list) else values
    if isinstance(first, dict):
        return first
    text = str(first).strip()
    if key in ("TRACKNUMBER", "DISCNUMBER"):
        return _leading_int(text)
    if not text:
        return None
    return _tag_value_summary(text)


def compare_props_row(ours: dict, ref: dict) -> list[tuple[str, object, object, bool]]:
    checks: list[tuple[str, object, object, bool]] = []
    ref_codec = ref.get("codec")
    if ref_codec:
        checks.append(("codec", ours.get("codec"), ref_codec, ours.get("codec") == ref_codec))
    for field in ("sample_rate", "channels"):
        if ref.get(field):
            checks.append((field, ours.get(field), ref[field], ours.get(field) == ref[field]))
    if ref_codec in LOSSLESS_CODECS and ref.get("bits_per_sample"):
        checks.append((
            "bits_per_sample",
            ours.get("bits_per_sample"),
            ref["bits_per_sample"],
            ours.get("bits_per_sample") == ref["bits_per_sample"],
        ))
    if ref.get("duration"):
        val = ours.get("duration")
        checks.append((
            "duration",
            val,
            ref["duration"],
            val is not None and _close(float(val), float(ref["duration"]), 0.005, 0.5),
        ))
    return checks


def compare_tags_row(ours: dict, ref: dict) -> list[tuple[str, object, object, bool]]:
    checks: list[tuple[str, object, object, bool]] = []
    ours_tags = ours.get("tags") or {}
    ref_tags = ref.get("tags") or {}
    for key in COMPARE_TAGS:
        ov = _norm_tag(ours_tags, key)
        rv = _norm_tag(ref_tags, key)
        if ov is not None or rv is not None:
            checks.append((key, ov, rv, ov == rv))
    return checks


def verify_writes(
    ok_entries: list[tuple[str, Path, dict]],
    out_dir: Path,
    *,
    patch: list[list[str]],
    portable: bool,
    decode_audio: bool,
    use_docker: bool,
    taglib_originals: dict[str, dict],
    workers: int,
    keep_copies: bool,
    check_pictures: bool = False,
) -> tuple[list[dict], list[dict]]:
    """Run disposable write + no-op + refusal-safety + decode/TagLib checks."""
    if not ok_entries:
        return [], []

    cases_dir = out_dir / "write-cases"
    cases_dir.mkdir(parents=True, exist_ok=True)

    prepared = []
    for idx, (suite_name, orig_path, read_row) in enumerate(ok_entries):
        suffix = orig_path.suffix.lower()
        safe_suffix = suffix if re.fullmatch(r"\.[a-z0-9]{1,8}", suffix) else ".bin"
        copy_path = cases_dir / f"case-{idx:05d}{safe_suffix}"
        shutil.copyfile(orig_path, copy_path)
        prepared.append({
            "suite": suite_name,
            "original": orig_path,
            "copy": copy_path,
            "container": read_row.get("container"),
            "codec": read_row.get("codec"),
            "before_sha256": sha256_file(copy_path),
            "before_ino": copy_path.stat().st_ino,
        })

    # Step 1: Apply patch to every disposable copy in one SBCL batch.
    first_rows = run_lisp_update_batch(
        [(item["copy"], patch) for item in prepared],
        out_dir,
        log_name="lisp-write-pass1.log",
        portable=portable,
    )

    succeeded_indices: list[int] = []
    write_results: list[dict] = []
    hard_failures: list[dict] = []

    for idx, (item, row) in enumerate(zip(prepared, first_rows)):
        copy_path: Path = item["copy"]
        after_sha = sha256_file(copy_path) if copy_path.exists() else None
        after_ino = copy_path.stat().st_ino if copy_path.exists() else None
        record = {
            "suite": item["suite"],
            "original": str(item["original"]),
            "copy": str(copy_path),
            "container": item["container"],
            "codec": item["codec"],
            "ok": bool(row.get("ok")),
            "changed": bool(row.get("changed")),
            "error_type": row.get("error_type"),
            "error": row.get("error"),
            "error_key": row.get("error_key"),
        }

        if row.get("ok"):
            # Verify logical patch application and preserved audio properties.
            before = row["before"]
            after = row["after"]
            expected_tags = dict(before.get("tags") or {})
            for key, *values in patch:
                if values:
                    expected_tags[key] = values
                else:
                    expected_tags.pop(key, None)
            prop_diffs = [
                k for k in ("container", "codec", "sample_rate", "channels", "duration", "pictures")
                if before.get(k) != after.get(k)
            ]
            if expected_tags != (after.get("tags") or {}):
                record["outcome"] = "hard_failure"
                record["failure_reason"] = "logical tag result does not match patch"
                hard_failures.append(record)
            elif prop_diffs:
                record["outcome"] = "hard_failure"
                record["failure_reason"] = f"audio properties changed after write: {prop_diffs}"
                hard_failures.append(record)
            else:
                record["outcome"] = "written"
                record["after_sha256"] = after_sha
                record["after_ino"] = after_ino
                succeeded_indices.append(idx)
        else:
            err_type = row.get("error_type")
            mutated = (after_sha != item["before_sha256"]) or (after_ino != item["before_ino"])
            if mutated:
                record["outcome"] = "hard_failure"
                record["failure_reason"] = f"refused write ({err_type}) mutated target bytes or inode"
                hard_failures.append(record)
            elif err_type in EXPECTED_WRITE_REFUSALS:
                record["outcome"] = "refused"
            else:
                record["outcome"] = "hard_failure"
                record["failure_reason"] = f"unexpected writer error condition: {err_type}: {row.get('error')}"
                hard_failures.append(record)
        write_results.append(record)

    # Step 2: Re-apply the exact same patch on all succeeded copies -> must be byte/inode no-op.
    if succeeded_indices:
        noop_rows = run_lisp_update_batch(
            [(prepared[i]["copy"], patch) for i in succeeded_indices],
            out_dir,
            log_name="lisp-write-noop.log",
            portable=portable,
        )
        for i, nrow in zip(succeeded_indices, noop_rows):
            rec = write_results[i]
            copy_path = prepared[i]["copy"]
            noop_sha = sha256_file(copy_path)
            noop_ino = copy_path.stat().st_ino
            if (not nrow.get("ok") or nrow.get("changed")
                    or noop_sha != rec["after_sha256"] or noop_ino != rec["after_ino"]):
                rec["outcome"] = "hard_failure"
                rec["failure_reason"] = (
                    f"no-op violation on repeated patch: ok={nrow.get('ok')} "
                    f"changed={nrow.get('changed')} sha_match={noop_sha == rec['after_sha256']} "
                    f"ino_match={noop_ino == rec['after_ino']}"
                )
                hard_failures.append(rec)
            else:
                rec["noop_verified"] = True

    # Step 2b: Optional embedded artwork round-trip & no-op check on succeeded copies.
    if check_pictures and succeeded_indices:
        pic_indices = [i for i in succeeded_indices if write_results[i]["outcome"] == "written"]
        if pic_indices:
            before_pic = {
                i: (sha256_file(prepared[i]["copy"]), prepared[i]["copy"].stat().st_ino)
                for i in pic_indices
            }
            pic_rows = run_lisp_update_batch(
                [(prepared[i]["copy"], [], "add-png") for i in pic_indices],
                out_dir,
                log_name="lisp-write-pictures.log",
                portable=portable,
            )
            pic_written: list[int] = []
            for i, prow in zip(pic_indices, pic_rows):
                rec = write_results[i]
                copy_path = prepared[i]["copy"]
                sha_now = sha256_file(copy_path)
                ino_now = copy_path.stat().st_ino
                if prow.get("ok"):
                    rec["picture_write"] = "written"
                    rec["after_pic_sha256"] = sha_now
                    rec["after_pic_ino"] = ino_now
                    pic_written.append(i)
                else:
                    err_type = prow.get("error_type")
                    bsha, bino = before_pic[i]
                    if sha_now != bsha or ino_now != bino:
                        rec["picture_write"] = "hard_failure"
                        rec["outcome"] = "hard_failure"
                        rec["failure_reason"] = f"refused picture write ({err_type}) mutated target"
                        hard_failures.append(rec)
                    elif err_type in EXPECTED_WRITE_REFUSALS:
                        rec["picture_write"] = "refused"
                        rec["picture_refusal_reason"] = prow.get("error")
                    else:
                        rec["picture_write"] = "hard_failure"
                        rec["outcome"] = "hard_failure"
                        rec["failure_reason"] = f"unexpected picture write error: {err_type}: {prow.get('error')}"
                        hard_failures.append(rec)
            if pic_written:
                pic_noop_rows = run_lisp_update_batch(
                    [(prepared[i]["copy"], [], "add-png") for i in pic_written],
                    out_dir,
                    log_name="lisp-write-pictures-noop.log",
                    portable=portable,
                )
                for i, pnrow in zip(pic_written, pic_noop_rows):
                    rec = write_results[i]
                    copy_path = prepared[i]["copy"]
                    if (not pnrow.get("ok") or pnrow.get("changed")
                            or sha256_file(copy_path) != rec["after_pic_sha256"]
                            or copy_path.stat().st_ino != rec["after_pic_ino"]):
                        rec["picture_write"] = "hard_failure"
                        rec["outcome"] = "hard_failure"
                        rec["failure_reason"] = "picture no-op violation on repeated update-pictures"
                        hard_failures.append(rec)
                    else:
                        rec["picture_noop_verified"] = True

    # Step 3: Independent ffmpeg PCM decode check for written files (only when original decodes cleanly).
    still_written = [i for i in succeeded_indices if write_results[i]["outcome"] == "written"]
    if decode_audio and still_written and shutil.which("ffmpeg"):
        def check_decode_pair(idx: int) -> tuple[int, dict, dict]:
            orig_dec = decode_pcm_hash(prepared[idx]["original"])
            if not orig_dec["ok"]:
                return idx, orig_dec, {"ok": False, "skipped": True}
            edit_dec = decode_pcm_hash(prepared[idx]["copy"])
            return idx, orig_dec, edit_dec

        with ThreadPoolExecutor(max_workers=max(1, workers)) as pool:
            futures = [pool.submit(check_decode_pair, i) for i in still_written]
            for future in as_completed(futures):
                idx, orig_dec, edit_dec = future.result()
                rec = write_results[idx]
                if not orig_dec["ok"]:
                    rec["audio_decode"] = "original_unusable"
                elif not edit_dec["ok"]:
                    rec["audio_decode"] = "edited_decode_failed"
                    rec["outcome"] = "hard_failure"
                    rec["failure_reason"] = f"ffmpeg decode failed after write: {edit_dec.get('error')}"
                    hard_failures.append(rec)
                elif (orig_dec["sha256"] != edit_dec["sha256"]
                      or orig_dec["pcm_bytes"] != edit_dec["pcm_bytes"]):
                    rec["audio_decode"] = "pcm_mismatch"
                    rec["outcome"] = "hard_failure"
                    rec["failure_reason"] = (
                        f"decoded PCM changed: orig=({orig_dec['pcm_bytes']}B, {orig_dec['sha256'][:12]}) "
                        f"edited=({edit_dec['pcm_bytes']}B, {edit_dec['sha256'][:12]})"
                    )
                    hard_failures.append(rec)
                else:
                    rec["audio_decode"] = "match"

    # Step 4: TagLib C++ structural readability regression check on edited copies.
    still_written = [i for i in succeeded_indices if write_results[i]["outcome"] == "written"]
    if use_docker and still_written:
        edited_paths = [prepared[i]["copy"] for i in still_written]
        taglib_after = run_taglib_cpp_batch(
            cases_dir, edited_paths, out_dir, log_name="taglib-cpp-after-write.log"
        )
        for i in still_written:
            rec = write_results[i]
            orig_key = str(prepared[i]["original"].resolve())
            copy_key = str(prepared[i]["copy"].resolve())
            orig_ref = taglib_originals.get(orig_key)
            after_ref = taglib_after.get(copy_key)
            if orig_ref and orig_ref.get("ok"):
                if not (after_ref and after_ref.get("ok")):
                    rec["taglib_cpp_after"] = "unreadable_regression"
                    rec["outcome"] = "hard_failure"
                    rec["failure_reason"] = (
                        f"TagLib C++ read original but failed after write: "
                        f"{(after_ref or {}).get('error')}"
                    )
                    hard_failures.append(rec)
                else:
                    rec["taglib_cpp_after"] = "ok"
            else:
                rec["taglib_cpp_after"] = "original_unreadable"

    # Clean up disposable copies for non-failing cases unless --keep-copies was requested.
    if not keep_copies:
        for rec in write_results:
            if rec["outcome"] != "hard_failure":
                try:
                    Path(rec["copy"]).unlink(missing_ok=True)
                except OSError:
                    pass

    return write_results, hard_failures


def format_summary(report: dict) -> str:
    lines = [
        "# Public Corpus Verification Summary",
        "",
        f"- Output: `{report['out_dir']}`",
        f"- Backend: `{'portable-streams' if report['portable'] else 'native-io'}`",
        f"- Mode: `{report['mode']}`",
        f"- Oracles: `ffprobe={'on' if report['oracles']['ffprobe'] else 'off'}`, "
        f"`ffmpeg-decode={'on' if report['oracles']['ffmpeg_decode'] else 'off'}`, "
        f"`taglib-cpp-docker={'on' if report['oracles']['taglib_cpp_docker'] else 'off'}`",
        "",
        "## Suites",
        "",
        "| Suite | Commit / Source | Files | OK | Unrecognized | Malformed | Hard Read Fails |",
        "|---|---|--:|--:|--:|--:|--:|",
    ]
    for s in report["suites"]:
        c = s["read_counts"]
        hard = c.get("unexpected_error", 0) + c.get("timeout", 0) + c.get("picture_error", 0) + c.get("missing", 0)
        rev = (s["commit"][:10] if s.get("commit") else s.get("source", "local"))
        lines.append(
            f"| {s['name']} | `{rev}` | {s['files']} | {c.get('ok', 0)} | "
            f"{c.get('unrecognized', 0)} | {c.get('malformed', 0)} | {hard} |"
        )

    by_container = report.get("read_by_container") or {}
    if by_container:
        lines += ["", "## Recognized Files by Container", "", "| Container | Count |", "|---|--:|"]
        for container, count in sorted(by_container.items(), key=lambda kv: (-kv[1], kv[0])):
            lines.append(f"| {container} | {count} |")

    for title, table in (
        ("Audio Properties vs ffprobe", report.get("ffprobe_agreement")),
        ("Core Tags vs TagLib C++ (note: per-property merge vs whole-tag-set)", report.get("taglib_tag_agreement")),
    ):
        if table:
            lines += ["", f"## {title}", "", "| Field | Agree | Compared | Rate |", "|---|--:|--:|--:|"]
            for field, stats in sorted(table.items()):
                rate = f"{100.0 * stats['agree'] / stats['total']:.1f}%" if stats["total"] else "-"
                lines.append(f"| {field} | {stats['agree']} | {stats['total']} | {rate} |")

    gaps = report.get("coverage_gaps") or []
    if gaps:
        lines += ["", f"## Reader Coverage Gaps ({len(gaps)} files read by reference in supported extensions, not OK in Lisp)", ""]
        by_ext = Counter(Path(g["path"]).suffix.lower() for g in gaps)
        lines.append("By extension: " + ", ".join(f"`{ext}`={n}" for ext, n in by_ext.most_common()))

    ws = report.get("write_summary")
    if ws:
        lines += [
            "",
            "## Writer Round-Trip Summary",
            "",
            f"- Tested: **{ws['tested']}** · Written & verified: **{ws['written']}** · "
            f"Safely refused: **{ws['refused']}** · **Hard failures: {ws['hard_failures']}**",
            f"- Audio PCM decode checks: `match={ws['audio_decode'].get('match', 0)}`, "
            f"`original_unusable={ws['audio_decode'].get('original_unusable', 0)}`",
        ]
        if ws.get("picture_write"):
            pw = ws["picture_write"]
            lines.append(
                f"- Embedded artwork checks: `written={pw.get('written', 0)}`, "
                f"`refused={pw.get('refused', 0)}`, `hard_failure={pw.get('hard_failure', 0)}`"
            )
        if ws.get("by_container"):
            lines += ["", "| Container | Written | Refused | Hard Fails |", "|---|--:|--:|--:|"]
            for cont, counts in sorted(ws["by_container"].items()):
                lines.append(
                    f"| {cont} | {counts.get('written', 0)} | "
                    f"{counts.get('refused', 0)} | {counts.get('hard_failure', 0)} |"
                )
        if ws.get("top_refusals"):
            lines += ["", "Top refusal reasons:"]
            for item in ws["top_refusals"][:10]:
                lines.append(f"- ({item['count']}x) `{item['container']}` `{item['error_type']}`: {item['reason']}")

    total_hard = len(report["read_hard_failures"]) + len(report["write_hard_failures"])
    lines += ["", f"## Verdict: **{'PASS' if total_hard == 0 else 'FAIL'}** ({total_hard} hard failures)"]
    return "\n".join(lines)


def build_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(
        description="Opt-in validation against shallow-cloned public audio-metadata test suites."
    )
    parser.add_argument("--list-suites", action="store_true", help="List built-in public suites and exit")
    parser.add_argument(
        "--suite",
        nargs="+",
        default=None,
        help="Suites to run (names from --list-suites, or 'all'). Defaults to taglib + mutagen + flac-rfc9639.",
    )
    parser.add_argument(
        "--dir",
        action="append",
        type=Path,
        default=[],
        help="Additional local corpus directory to validate (repeatable).",
    )
    parser.add_argument("--cache", type=Path, default=DEFAULT_CACHE, help=f"Clone cache dir (default: {DEFAULT_CACHE})")
    parser.add_argument("--out", type=Path, default=None, help="Output directory for logs and report.json")
    parser.add_argument("--overwrite", action="store_true", help="Allow reusing an existing --out directory")
    parser.add_argument("--refresh", action="store_true", help="Refresh cached git clones from origin")
    parser.add_argument("--offline", action="store_true", help="Use cached clones only; fail if a suite is missing")
    parser.add_argument("--portable", action="store_true", help="Run Lisp reader/writer with TAGSMITH_PORTABLE_IO=1")
    parser.add_argument("--mode", choices=("read", "write", "all"), default="all", help="Checks to run (default: all)")
    parser.add_argument("--limit", type=int, default=None, help="Max files discovered per suite")
    parser.add_argument("--write-limit", type=int, default=None, help="Max recognized files to write-test")
    parser.add_argument("--max-size-mb", type=float, default=64.0, help="Skip files larger than this MiB (default: 64)")
    parser.add_argument("--all-files", action="store_true", help="Include non-audio files (docs/images) as negative inputs")
    parser.add_argument("--no-ref", action="store_true", help="Disable all external differential oracles")
    parser.add_argument("--no-docker", action="store_true", help="Disable TagLib C++ Docker oracle")
    parser.add_argument("--no-ffprobe", action="store_true", help="Disable ffprobe differential oracle")
    parser.add_argument("--no-decode", action="store_true", help="Disable ffmpeg PCM decode verification on writes")
    parser.add_argument("--strict-diff", action="store_true", help="Exit nonzero on differential mismatches too")
    parser.add_argument("--keep-copies", action="store_true", help="Keep passing disposable write copies")
    parser.add_argument("--check-pictures", action="store_true", help="Also verify embedded PNG artwork round-trip & no-op on written copies")
    parser.add_argument("--workers", type=int, default=min(8, os.cpu_count() or 4), help="Parallel workers for ffprobe/ffmpeg")
    return parser


def resolve_suites(requested: list[str] | None, extra_dirs: list[Path]) -> list[SuiteSpec]:
    if requested is None:
        if extra_dirs:
            return []
        return [s for s in SUITES.values() if s.default]
    selected: list[SuiteSpec] = []
    seen: set[str] = set()
    for name in requested:
        if name == "all":
            for s in SUITES.values():
                if s.name not in seen:
                    selected.append(s)
                    seen.add(s.name)
        elif name in SUITES:
            if name not in seen:
                selected.append(SUITES[name])
                seen.add(name)
        else:
            raise ValueError(f"Unknown suite {name!r}; available: {', '.join(SUITES)}")
    return selected


def main(argv: list[str] | None = None) -> int:
    parser = build_parser()
    args = parser.parse_args(argv)

    if args.list_suites:
        for suite in SUITES.values():
            tag = " [default]" if suite.default else ""
            paths = ", ".join(suite.sparse_paths) if suite.sparse_paths else "(full repo)"
            print(f"{suite.name:15s} {suite.url}  sparse={paths}{tag}\n{'':16s}{suite.description}")
        return 0

    try:
        suites = resolve_suites(args.suite, args.dir)
    except ValueError as exc:
        print(f"Error: {exc}", file=sys.stderr)
        return 2

    if not suites and not args.dir:
        print("Error: no suites or --dir specified", file=sys.stderr)
        return 2

    if args.out is None:
        stamp = datetime.datetime.now(datetime.timezone.utc).strftime("%Y%m%dT%H%M%SZ")
        out_dir = (DEFAULT_RUNS / stamp).resolve()
    else:
        out_dir = args.out.resolve()

    if (out_dir / "report.json").exists() and not args.overwrite:
        print(f"Error: {out_dir / 'report.json'} already exists; pass --overwrite or a fresh --out", file=sys.stderr)
        return 2
    out_dir.mkdir(parents=True, exist_ok=True)

    use_ffprobe = (not args.no_ref) and (not args.no_ffprobe) and bool(shutil.which("ffprobe"))
    use_docker = (not args.no_ref) and (not args.no_docker) and docker_image_available()
    use_decode = (not args.no_decode) and bool(shutil.which("ffmpeg"))

    max_bytes = int(args.max_size_mb * 1024 * 1024) if args.max_size_mb > 0 else None

    suite_roots: list[dict] = []
    all_entries: list[tuple[str, Path]] = []
    t0 = time.monotonic()

    for suite in suites:
        print(f"[clone/cache] {suite.name} ({suite.url}) ...", flush=True)
        root, commit = clone_or_update_suite(suite, args.cache.resolve(), refresh=args.refresh, offline=args.offline)
        files = discover_files(root, suite.sparse_paths, all_files=args.all_files,
                               max_bytes=max_bytes, limit=args.limit)
        suite_roots.append({
            "name": suite.name,
            "source": suite.url,
            "root": root,
            "commit": commit,
            "files": files,
        })
        all_entries.extend((suite.name, p) for p in files)
        print(f"  -> {len(files)} files (HEAD {commit[:10] if commit else '?'})", flush=True)

    for idx, local_dir in enumerate(args.dir):
        resolved = local_dir.resolve()
        if not resolved.is_dir():
            print(f"Error: --dir {resolved} is not a directory", file=sys.stderr)
            return 2
        name = resolved.name or f"local-{idx}"
        files = discover_files(resolved, (), all_files=args.all_files, max_bytes=max_bytes, limit=args.limit)
        suite_roots.append({
            "name": name,
            "source": str(resolved),
            "root": resolved,
            "commit": None,
            "files": files,
        })
        all_entries.extend((name, p) for p in files)
        print(f"[local] {name} ({resolved}) -> {len(files)} files", flush=True)

    # Phase 1: Lisp reader on every file.
    print(f"[read] Running Lisp reader on {len(all_entries)} files...", flush=True)
    read_rows = run_lisp_read([p for _, p in all_entries], out_dir, portable=args.portable)

    with (out_dir / "read-results.jsonl").open("w", encoding="utf-8") as handle:
        for suite_name, path in all_entries:
            row = read_rows.get(str(path), {"path": str(path), "ok": False, "status": "missing"})
            handle.write(json.dumps({"suite": suite_name, **row}, ensure_ascii=False) + "\n")

    read_hard_failures: list[dict] = []
    read_by_container: Counter[str] = Counter()
    suite_reports: list[dict] = []
    ok_entries: list[tuple[str, Path, dict]] = []

    for s in suite_roots:
        counts: Counter[str] = Counter()
        for path in s["files"]:
            row = read_rows.get(str(path))
            if row is None:
                counts["missing"] += 1
                read_hard_failures.append({"suite": s["name"], "path": str(path), "reason": "missing from probe output"})
                continue
            status = row.get("status", "ok" if row.get("ok") else "unknown")
            counts[status] += 1
            if status in ("unexpected_error", "timeout"):
                read_hard_failures.append({
                    "suite": s["name"],
                    "path": str(path),
                    "status": status,
                    "error_type": row.get("error_type"),
                    "error": row.get("error"),
                })
            elif status == "ok":
                if row.get("container"):
                    read_by_container[row["container"]] += 1
                if row.get("picture_error"):
                    counts["picture_error"] += 1
                    read_hard_failures.append({
                        "suite": s["name"],
                        "path": str(path),
                        "status": "picture_error",
                        "error": row["picture_error"],
                    })
                else:
                    ok_entries.append((s["name"], path, row))
        suite_reports.append({
            "name": s["name"],
            "source": s["source"],
            "commit": s["commit"],
            "files": len(s["files"]),
            "read_counts": dict(counts),
        })

    # Phase 2: External differential oracles (read comparison).
    taglib_rows: dict[str, dict] = {}
    if use_docker:
        print(f"[ref] Running TagLib C++ Docker oracle across {len(suite_roots)} suite(s)...", flush=True)
        for s in suite_roots:
            if not s["files"]:
                continue
            taglib_rows.update(
                run_taglib_cpp_batch(s["root"], s["files"], out_dir, f"taglib-cpp-{s['name']}.log")
            )

    ffprobe_rows: dict[str, dict] = {}
    if use_ffprobe:
        probe_targets = [
            p for _, p in all_entries
            if (read_rows.get(str(p), {}).get("status") == "ok"
                or p.suffix.lower() in SUPPORTED_EXTENSIONS)
        ]
        print(f"[ref] Running ffprobe on {len(probe_targets)} candidate files...", flush=True)
        ffprobe_rows = run_ffprobe_batch(probe_targets, args.workers)

    ffprobe_agreement: dict[str, dict[str, int]] = defaultdict(lambda: {"agree": 0, "total": 0})
    taglib_agreement: dict[str, dict[str, int]] = defaultdict(lambda: {"agree": 0, "total": 0})
    mismatches: list[dict] = []
    coverage_gaps: list[dict] = []

    for suite_name, path in all_entries:
        pstr = str(path)
        ours = read_rows.get(pstr, {})
        ours_ok = ours.get("status") == "ok"

        tref = taglib_rows.get(pstr)
        fref = ffprobe_rows.get(pstr)

        if not ours_ok and path.suffix.lower() in SUPPORTED_EXTENSIONS:
            ref_read_by = []
            if tref and tref.get("ok"):
                ref_read_by.append("taglib-cpp")
            if fref and fref.get("ok"):
                ref_read_by.append("ffprobe")
            if ref_read_by:
                coverage_gaps.append({
                    "suite": suite_name,
                    "path": pstr,
                    "lisp_status": ours.get("status"),
                    "lisp_error": ours.get("error"),
                    "read_by": ref_read_by,
                })

        if ours_ok and fref and fref.get("ok"):
            for field, ov, rv, agrees in compare_props_row(ours, fref):
                ffprobe_agreement[field]["total"] += 1
                ffprobe_agreement[field]["agree"] += int(agrees)
                if not agrees:
                    mismatches.append({
                        "oracle": "ffprobe",
                        "suite": suite_name,
                        "path": pstr,
                        "container": ours.get("container"),
                        "field": field,
                        "ours": ov,
                        "ref": rv,
                    })

        if ours_ok and tref and tref.get("ok"):
            for field, ov, rv, agrees in compare_tags_row(ours, tref):
                taglib_agreement[field]["total"] += 1
                taglib_agreement[field]["agree"] += int(agrees)
                if not agrees:
                    mismatches.append({
                        "oracle": "taglib-cpp",
                        "suite": suite_name,
                        "path": pstr,
                        "container": ours.get("container"),
                        "field": field,
                        "ours": ov,
                        "ref": rv,
                    })

    with (out_dir / "mismatches.jsonl").open("w", encoding="utf-8") as handle:
        for m in mismatches:
            handle.write(json.dumps(m, ensure_ascii=False) + "\n")

    # Phase 3: Writer round-trip & refusal safety.
    write_results: list[dict] = []
    write_hard_failures: list[dict] = []
    write_summary: dict | None = None

    if args.mode in ("write", "all"):
        targets = ok_entries[:args.write_limit] if args.write_limit is not None else ok_entries
        print(f"[write] Running disposable write round-trip on {len(targets)} recognized files...", flush=True)
        write_results, write_hard_failures = verify_writes(
            targets,
            out_dir,
            patch=DEFAULT_WRITE_PATCH,
            portable=args.portable,
            decode_audio=use_decode,
            use_docker=use_docker,
            taglib_originals=taglib_rows,
            workers=args.workers,
            keep_copies=args.keep_copies,
            check_pictures=args.check_pictures,
        )
        with (out_dir / "write-results.jsonl").open("w", encoding="utf-8") as handle:
            for r in write_results:
                handle.write(json.dumps(r, ensure_ascii=False) + "\n")

        by_container: dict[str, Counter[str]] = defaultdict(Counter)
        decode_counts: Counter[str] = Counter()
        picture_counts: Counter[str] = Counter()
        refusal_reasons: Counter[tuple[str, str, str]] = Counter()
        for r in write_results:
            cont = r.get("container") or "unknown"
            by_container[cont][r["outcome"]] += 1
            if r.get("audio_decode"):
                decode_counts[r["audio_decode"]] += 1
            if r.get("picture_write"):
                picture_counts[r["picture_write"]] += 1
            if r["outcome"] == "refused":
                reason = (r.get("error") or "").split("\n", 1)[0]
                reason = re.sub(r"^/[^:]+:\s*", "", reason)
                reason = re.sub(r"\s+in\s+/.*", "", reason)[:140]
                refusal_reasons[(cont, r.get("error_type") or "", reason)] += 1

        write_summary = {
            "tested": len(write_results),
            "written": sum(1 for r in write_results if r["outcome"] == "written"),
            "refused": sum(1 for r in write_results if r["outcome"] == "refused"),
            "hard_failures": len(write_hard_failures),
            "audio_decode": dict(decode_counts),
            "picture_write": dict(picture_counts) if picture_counts else None,
            "by_container": {k: dict(v) for k, v in by_container.items()},
            "top_refusals": [
                {"container": c, "error_type": et, "reason": rsn, "count": cnt}
                for (c, et, rsn), cnt in refusal_reasons.most_common(25)
            ],
        }

    report = {
        "generated_at": datetime.datetime.now(datetime.timezone.utc).isoformat(),
        "elapsed_seconds": round(time.monotonic() - t0, 2),
        "out_dir": str(out_dir),
        "portable": args.portable,
        "mode": args.mode,
        "oracles": {
            "ffprobe": use_ffprobe,
            "ffmpeg_decode": use_decode,
            "taglib_cpp_docker": use_docker,
        },
        "suites": suite_reports,
        "read_by_container": dict(read_by_container),
        "read_hard_failures": read_hard_failures,
        "ffprobe_agreement": dict(ffprobe_agreement),
        "taglib_tag_agreement": dict(taglib_agreement),
        "mismatch_count": len(mismatches),
        "coverage_gaps": coverage_gaps,
        "write_summary": write_summary,
        "write_hard_failures": write_hard_failures,
    }
    (out_dir / "report.json").write_text(json.dumps(report, ensure_ascii=False, indent=2) + "\n", encoding="utf-8")

    print()
    print(format_summary(report))

    if read_hard_failures or write_hard_failures:
        return 1
    if args.strict_diff and mismatches:
        return 1
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
