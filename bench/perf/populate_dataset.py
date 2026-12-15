#!/usr/bin/env python3
"""Populate a real-world multi-format audio dataset for performance benchmarks.

Two modes:
  1. Public mode (default):
     Downloads the Creative Commons lossless FLAC soundtrack album for the open movie
     "Sintel" by Jan Morgenstern from Xiph.org (9 real full-length 44.1 kHz / 16-bit
     stereo tracks + 200dpi album artwork, ~60 MB zip), caches it outside the repo,
     encodes each track into 9 real-world container formats (FLAC, MP3, M4A/AAC,
     Ogg Vorbis, Ogg Opus, WAV, AIFF, WavPack, WMA) using ffmpeg, and populates every
     file with realistic metadata tags, container padding, and embedded JPEG artwork.

  2. Local mode (--local DIR):
     Scans an existing local music library, draws a reproducible stratified sample per
     audio format (skipping tiny stub files), and writes the same manifest.json format
     so run_benchmarks.py can benchmark directly against your own files (on disposable
     copies for all write benchmarks).
"""

from __future__ import annotations

import argparse
import base64
from collections import defaultdict
from concurrent.futures import ThreadPoolExecutor, as_completed
import hashlib
import json
import os
from pathlib import Path
import random
import shutil
import struct
import subprocess
import sys
import tempfile
import urllib.request
import zipfile

SINTEL_URL = "https://media.xiph.org/sintel/Jan_Morgenstern-Sintel-FLAC.zip"
SINTEL_ZIP_NAME = "Jan_Morgenstern-Sintel-FLAC.zip"

DEFAULT_FORMATS = ["flac", "mp3", "m4a", "ogg", "opus", "wav", "aiff", "wv", "wma"]

EXT_TO_FORMAT = {
    ".flac": "flac",
    ".mp3": "mp3",
    ".m4a": "m4a",
    ".ogg": "ogg",
    ".oga": "ogg",
    ".opus": "opus",
    ".wav": "wav",
    ".aiff": "aiff",
    ".aif": "aiff",
    ".wv": "wv",
    ".wma": "wma",
}

SINTEL_TRACKS = [
    ("1-Snow_Fight.flac", 1, "Snow Fight"),
    ("2-Finding_Scales-Chicken_Run.flac", 2, "Finding Scales / Chicken Run"),
    ("3-The_Ziggurat.flac", 3, "The Ziggurat"),
    ("4-Expedition.flac", 4, "Expedition"),
    ("5-Dragon_Blood_Tree.flac", 5, "Dragon Blood Tree"),
    ("6-Cave_Fight-Lament.flac", 6, "Cave Fight / Lament"),
    ("7-I_Move_On-Sintels_Song.flac", 7, "I Move On (Sintel's Song)"),
    ("8-Circling_Dragons.flac", 8, "Circling Dragons"),
    ("9-Trailer_Music.flac", 9, "Trailer Music"),
]


def ensure_mutagen():
    try:
        import mutagen  # noqa: F401
        return
    except ImportError:
        venv_py = Path(tempfile.gettempdir()) / "tagsmith-perf-venv" / "bin" / "python"
        if venv_py.exists() and Path(sys.executable).resolve() != venv_py.resolve():
            os.execv(str(venv_py), [str(venv_py), *sys.argv])
        raise SystemExit(
            "mutagen is required for dataset population. Install it or run with "
            "a Python environment that has mutagen (e.g. /tmp/tagsmith-perf-venv/bin/python)."
        )


def download_with_cache(url: str, dest: Path) -> Path:
    dest.parent.mkdir(parents=True, exist_ok=True)
    if dest.exists() and dest.stat().st_size > 0:
        return dest
    tmp = dest.with_suffix(dest.suffix + ".part")
    print(f"Downloading {url} -> {dest} ...", file=sys.stderr)
    req = urllib.request.Request(url, headers={"User-Agent": "tagsmith-perf-bench/1.0"})
    with urllib.request.urlopen(req, timeout=120) as resp, tmp.open("wb") as out:
        shutil.copyfileobj(resp, out, 256 * 1024)
    tmp.replace(dest)
    return dest


def run_ffmpeg(args: list[str]) -> None:
    cmd = ["ffmpeg", "-hide_banner", "-loglevel", "error", "-y", *args]
    res = subprocess.run(cmd, capture_output=True, text=True)
    if res.returncode != 0:
        raise RuntimeError(f"ffmpeg failed ({res.returncode}): {' '.join(cmd)}\n{res.stderr}")


def make_cover_variants(src_jpg: Path, out_dir: Path) -> tuple[Path, Path]:
    """Produce realistic initial (~100 KB) and replacement (~200 KB) JPEG covers."""
    initial = out_dir / "cover_initial.jpg"
    replacement = out_dir / "cover_replacement.jpg"
    if not initial.exists():
        run_ffmpeg([
            "-i", str(src_jpg),
            "-vf", "scale=600:600:force_original_aspect_ratio=increase,crop=600:600",
            "-q:v", "4",
            str(initial),
        ])
    if not replacement.exists():
        # Larger, higher-quality replacement cover so cover-replacement benchmarks
        # reliably exceed existing padding/cover slots across all container formats.
        run_ffmpeg([
            "-i", str(src_jpg),
            "-vf", "scale=1000:1000:force_original_aspect_ratio=increase,crop=1000:1000",
            "-q:v", "2",
            str(replacement),
        ])
    return initial, replacement


def make_synthetic_cover(dest: Path, size: int = 900) -> Path:
    """Create a realistic photographic-entropy JPEG cover when local mode has none."""
    if dest.exists():
        return dest
    run_ffmpeg([
        "-f", "lavfi",
        "-i", f"mandelbrot=size={size}x{size}:rate=1",
        "-frames:v", "1",
        "-q:v", "2",
        str(dest),
    ])
    return dest


def encode_format(src_flac: Path, dst: Path, fmt: str) -> None:
    dst.parent.mkdir(parents=True, exist_ok=True)
    if fmt == "flac":
        # Re-encode audio cleanly with standard FLAC framing (no source cover/tags yet;
        # we apply uniform realistic tags + 8 KiB padding + cover next).
        run_ffmpeg(["-i", str(src_flac), "-map", "0:a:0", "-map_metadata", "-1",
                    "-c:a", "flac", "-compression_level", "5", str(dst)])
    elif fmt == "mp3":
        run_ffmpeg(["-i", str(src_flac), "-map", "0:a:0", "-map_metadata", "-1",
                    "-c:a", "libmp3lame", "-q:a", "0", str(dst)])
    elif fmt == "m4a":
        run_ffmpeg(["-i", str(src_flac), "-map", "0:a:0", "-map_metadata", "-1",
                    "-c:a", "aac", "-b:a", "256k", "-movflags", "+faststart", str(dst)])
    elif fmt == "ogg":
        run_ffmpeg(["-i", str(src_flac), "-map", "0:a:0", "-map_metadata", "-1",
                    "-c:a", "vorbis", "-strict", "-2", "-q:a", "5", str(dst)])
    elif fmt == "opus":
        run_ffmpeg(["-i", str(src_flac), "-map", "0:a:0", "-map_metadata", "-1",
                    "-c:a", "libopus", "-b:a", "160k", str(dst)])
    elif fmt == "wav":
        run_ffmpeg(["-i", str(src_flac), "-map", "0:a:0", "-map_metadata", "-1",
                    "-c:a", "pcm_s16le", str(dst)])
    elif fmt == "aiff":
        run_ffmpeg(["-i", str(src_flac), "-map", "0:a:0", "-map_metadata", "-1",
                    "-c:a", "pcm_s16be", str(dst)])
    elif fmt == "wv":
        run_ffmpeg(["-i", str(src_flac), "-map", "0:a:0", "-map_metadata", "-1",
                    "-c:a", "wavpack", str(dst)])
    elif fmt == "wma":
        run_ffmpeg(["-i", str(src_flac), "-map", "0:a:0", "-map_metadata", "-1",
                    "-c:a", "wmav2", "-b:a", "192k", str(dst)])
    else:
        raise ValueError(f"Unsupported format: {fmt}")


def pack_asf_picture(jpeg_bytes: bytes, mime: str = "image/jpeg", desc: str = "Front Cover", pic_type: int = 3) -> bytes:
    mime_u16 = mime.encode("utf-16-le") + b"\x00\x00"
    desc_u16 = desc.encode("utf-16-le") + b"\x00\x00"
    return struct.pack("<BI", pic_type, len(jpeg_bytes)) + mime_u16 + desc_u16 + jpeg_bytes


def tag_file_mutagen(path: Path, fmt: str, track_num: int, title: str, cover_bytes: bytes) -> None:
    """Populate realistic real-world tags, standard padding, and front cover art."""
    import mutagen
    from mutagen.aiff import AIFF
    from mutagen.apev2 import APEBinaryValue, APEv2
    from mutagen.asf import ASF, ASFByteArrayAttribute, ASFUnicodeAttribute
    from mutagen.flac import FLAC, Picture
    from mutagen.id3 import (
        APIC, COMM, TALB, TCOM, TCON, TCOP, TDRC, TIT2, TPE1, TPE2, TPOS, TPUB, TRCK,
    )
    from mutagen.mp3 import MP3
    from mutagen.mp4 import MP4, MP4Cover
    from mutagen.oggopus import OggOpus
    from mutagen.oggvorbis import OggVorbis
    from mutagen.wave import WAVE
    from mutagen.wavpack import WavPack

    artist = "Jan Morgenstern"
    album = "Sintel — Original Motion Picture Soundtrack"
    albumartist = "Jan Morgenstern"
    date = "2010"
    genres = ["Soundtrack", "Classical"]
    comment = "Original score from the Blender Foundation open movie Sintel"
    label = "Blender Foundation"
    composer = "Jan Morgenstern"
    copyright_str = "Creative Commons Attribution 3.0"

    if fmt == "flac":
        audio = FLAC(path)
        audio.clear()
        audio.clear_pictures()
        audio["TITLE"] = [title]
        audio["ARTIST"] = [artist]
        audio["ALBUM"] = [album]
        audio["ALBUMARTIST"] = [albumartist]
        audio["DATE"] = [date]
        audio["GENRE"] = genres
        audio["TRACKNUMBER"] = [str(track_num)]
        audio["DISCNUMBER"] = ["1"]
        audio["COMMENT"] = [comment]
        audio["LABEL"] = [label]
        audio["COMPOSER"] = [composer]
        audio["COPYRIGHT"] = [copyright_str]
        pic = Picture()
        pic.type = 3
        pic.mime = "image/jpeg"
        pic.desc = "Front Cover"
        pic.width = 600
        pic.height = 600
        pic.depth = 24
        pic.data = cover_bytes
        audio.add_picture(pic)
        audio.save(padding=lambda _info: 8192)
    elif fmt in ("mp3", "wav", "aiff"):
        cls = {"mp3": MP3, "wav": WAVE, "aiff": AIFF}[fmt]
        audio = cls(path)
        if audio.tags is None:
            audio.add_tags()
        tags = audio.tags
        tags.clear()
        tags.add(TIT2(encoding=3, text=[title]))
        tags.add(TPE1(encoding=3, text=[artist]))
        tags.add(TALB(encoding=3, text=[album]))
        tags.add(TPE2(encoding=3, text=[albumartist]))
        tags.add(TDRC(encoding=3, text=[date]))
        tags.add(TCON(encoding=3, text=genres))
        tags.add(TRCK(encoding=3, text=[str(track_num)]))
        tags.add(TPOS(encoding=3, text=["1"]))
        tags.add(COMM(encoding=3, lang="eng", desc="", text=[comment]))
        tags.add(TPUB(encoding=3, text=[label]))
        tags.add(TCOM(encoding=3, text=[composer]))
        tags.add(TCOP(encoding=3, text=[copyright_str]))
        tags.add(APIC(encoding=3, mime="image/jpeg", type=3, desc="Front Cover", data=cover_bytes))
        if fmt == "mp3":
            audio.save(v2_version=4, padding=lambda _info: 2048)
        else:
            audio.save(v2_version=4)
    elif fmt == "m4a":
        audio = MP4(path)
        if audio.tags is None:
            audio.add_tags()
        tags = audio.tags
        tags.clear()
        tags["\xa9nam"] = [title]
        tags["\xa9ART"] = [artist]
        tags["\xa9alb"] = [album]
        tags["aART"] = [albumartist]
        tags["\xa9day"] = [date]
        tags["\xa9gen"] = genres
        tags["trkn"] = [(track_num, 0)]
        tags["disk"] = [(1, 0)]
        tags["\xa9cmt"] = [comment]
        tags["\xa9wrt"] = [composer]
        tags["cprt"] = [copyright_str]
        tags["----:com.apple.iTunes:LABEL"] = [label.encode("utf-8")]
        tags["covr"] = [MP4Cover(cover_bytes, imageformat=MP4Cover.FORMAT_JPEG)]
        audio.save(padding=lambda _info: 4096)
    elif fmt in ("ogg", "opus"):
        cls = OggVorbis if fmt == "ogg" else OggOpus
        audio = cls(path)
        audio["TITLE"] = [title]
        audio["ARTIST"] = [artist]
        audio["ALBUM"] = [album]
        audio["ALBUMARTIST"] = [albumartist]
        audio["DATE"] = [date]
        audio["GENRE"] = genres
        audio["TRACKNUMBER"] = [str(track_num)]
        audio["DISCNUMBER"] = ["1"]
        audio["COMMENT"] = [comment]
        audio["LABEL"] = [label]
        audio["COMPOSER"] = [composer]
        audio["COPYRIGHT"] = [copyright_str]
        pic = Picture()
        pic.type = 3
        pic.mime = "image/jpeg"
        pic.desc = "Front Cover"
        pic.width = 600
        pic.height = 600
        pic.depth = 24
        pic.data = cover_bytes
        audio["METADATA_BLOCK_PICTURE"] = [base64.b64encode(pic.write()).decode("ascii")]
        audio.save()
    elif fmt == "wv":
        audio = WavPack(path)
        if audio.tags is None:
            audio.add_tags()
        tags = audio.tags
        tags.clear()
        tags["Title"] = title
        tags["Artist"] = artist
        tags["Album"] = album
        tags["Album Artist"] = albumartist
        tags["Year"] = date
        tags["Genre"] = genres
        tags["Track"] = str(track_num)
        tags["Disc"] = "1"
        tags["Comment"] = comment
        tags["Label"] = label
        tags["Composer"] = composer
        tags["Copyright"] = copyright_str
        tags["Cover Art (Front)"] = APEBinaryValue(b"cover.jpg\x00" + cover_bytes)
        audio.save()
    elif fmt == "wma":
        audio = ASF(path)
        if audio.tags is None:
            audio.add_tags()
        tags = audio.tags
        tags.clear()
        tags["Title"] = [ASFUnicodeAttribute(title)]
        tags["Author"] = [ASFUnicodeAttribute(artist)]
        tags["WM/AlbumTitle"] = [ASFUnicodeAttribute(album)]
        tags["WM/AlbumArtist"] = [ASFUnicodeAttribute(albumartist)]
        tags["WM/Year"] = [ASFUnicodeAttribute(date)]
        tags["WM/Genre"] = [ASFUnicodeAttribute(g) for g in genres]
        tags["WM/TrackNumber"] = [ASFUnicodeAttribute(str(track_num))]
        tags["WM/PartOfSet"] = [ASFUnicodeAttribute("1")]
        tags["Description"] = [ASFUnicodeAttribute(comment)]
        tags["WM/Publisher"] = [ASFUnicodeAttribute(label)]
        tags["WM/Composer"] = [ASFUnicodeAttribute(composer)]
        tags["Copyright"] = [ASFUnicodeAttribute(copyright_str)]
        tags["WM/Picture"] = [ASFByteArrayAttribute(pack_asf_picture(cover_bytes))]
        audio.save()
    else:
        raise ValueError(f"Unsupported format: {fmt}")


def probe_duration(path: Path) -> float:
    import mutagen
    f = mutagen.File(path)
    if f is not None and f.info is not None and hasattr(f.info, "length"):
        return float(f.info.length)
    return 0.0


def populate_public(args: argparse.Namespace) -> dict:
    cache_dir = Path(args.cache).resolve()
    out_dir = Path(args.out).resolve()
    out_dir.mkdir(parents=True, exist_ok=True)

    zip_path = download_with_cache(SINTEL_URL, cache_dir / SINTEL_ZIP_NAME)
    extract_dir = cache_dir / "sintel_extracted"
    if not (extract_dir / "Jan_Morgenstern-Sintel-FLAC" / "1-Snow_Fight.flac").exists():
        extract_dir.mkdir(parents=True, exist_ok=True)
        with zipfile.ZipFile(zip_path) as zf:
            zf.extractall(extract_dir)

    src_root = extract_dir / "Jan_Morgenstern-Sintel-FLAC"
    cover_initial, cover_replacement = make_cover_variants(src_root / "Cover-200dpi.jpg", out_dir)
    cover_bytes = cover_initial.read_bytes()

    formats = [f.strip().lower() for f in args.formats.split(",") if f.strip()]
    tracks = SINTEL_TRACKS[: args.tracks]

    jobs = []
    for src_name, track_num, title in tracks:
        src_flac = src_root / src_name
        stem = f"{track_num:02d}_{src_flac.stem.split('-', 1)[1].lower()}"
        for fmt in formats:
            dst = out_dir / "files" / fmt / f"{stem}.{fmt}"
            jobs.append((src_flac, dst, fmt, track_num, title))

    def build_one(job):
        src_flac, dst, fmt, track_num, title = job
        if args.force or not dst.exists() or dst.stat().st_size == 0:
            encode_format(src_flac, dst, fmt)
            tag_file_mutagen(dst, fmt, track_num, title, cover_bytes)
        return {
            "path": str(dst),
            "rel_path": str(dst.relative_to(out_dir)),
            "format": fmt,
            "size_bytes": dst.stat().st_size,
            "duration_sec": round(probe_duration(dst), 3),
            "track_index": track_num,
            "initial_title": title,
            "initial_artist": "Jan Morgenstern",
        }

    print(f"Building {len(jobs)} real-world audio files across {len(formats)} formats...", file=sys.stderr)
    entries = []
    workers = min(os.cpu_count() or 4, 8)
    with ThreadPoolExecutor(max_workers=workers) as pool:
        futs = {pool.submit(build_one, job): job for job in jobs}
        done = 0
        for fut in as_completed(futs):
            entries.append(fut.result())
            done += 1
            if done % 10 == 0 or done == len(jobs):
                print(f"  [{done}/{len(jobs)}] prepared", file=sys.stderr)

    entries.sort(key=lambda e: (formats.index(e["format"]), e["track_index"]))
    return {
        "source": "public:xiph-sintel",
        "source_description": "Jan Morgenstern — Sintel Soundtrack (CC-BY 3.0, Xiph.org), transcoded to 9 real-world formats with standard metadata, padding, and embedded JPEG cover art",
        "source_url": SINTEL_URL,
        "dataset_dir": str(out_dir),
        "cover_initial": str(cover_initial),
        "cover_initial_bytes": cover_initial.stat().st_size,
        "cover_replacement": str(cover_replacement),
        "cover_replacement_bytes": cover_replacement.stat().st_size,
        "formats": formats,
        "file_count": len(entries),
        "total_bytes": sum(e["size_bytes"] for e in entries),
        "files": entries,
    }


def extract_first_title_artist(path: Path) -> tuple[str, str]:
    import mutagen
    try:
        f = mutagen.File(path, easy=True)
        if f and f.tags:
            title = (f.tags.get("title") or [""])[0]
            artist = (f.tags.get("artist") or [""])[0]
            return str(title), str(artist)
    except Exception:
        pass
    return "", ""


def populate_local(args: argparse.Namespace) -> dict:
    local_root = Path(args.local).expanduser().resolve()
    if not local_root.is_dir():
        raise SystemExit(f"Local directory does not exist: {local_root}")
    out_dir = Path(args.out).resolve()
    out_dir.mkdir(parents=True, exist_ok=True)

    wanted_formats = set(f.strip().lower() for f in args.formats.split(",") if f.strip())
    min_bytes = args.min_size_kb * 1024

    by_format: dict[str, list[Path]] = defaultdict(list)
    for root, _, filenames in os.walk(local_root):
        for fn in filenames:
            p = Path(root) / fn
            fmt = EXT_TO_FORMAT.get(p.suffix.lower())
            if fmt and fmt in wanted_formats:
                try:
                    sz = p.stat().st_size
                except OSError:
                    continue
                if sz >= min_bytes:
                    by_format[fmt].append(p)

    rng = random.Random(args.seed)
    formats_present = [f for f in DEFAULT_FORMATS if f in by_format]
    entries = []
    for fmt in formats_present:
        candidates = sorted(by_format[fmt])
        rng.shuffle(candidates)
        chosen = candidates[: args.per_format]
        for idx, p in enumerate(chosen, 1):
            title, artist = extract_first_title_artist(p)
            target_path = p
            if args.copy_local:
                dst = out_dir / "files" / fmt / f"{idx:03d}_{p.name}"
                dst.parent.mkdir(parents=True, exist_ok=True)
                if args.force or not dst.exists():
                    shutil.copy2(p, dst)
                target_path = dst
            entries.append({
                "path": str(target_path),
                "rel_path": str(p.relative_to(local_root)),
                "format": fmt,
                "size_bytes": target_path.stat().st_size,
                "duration_sec": round(probe_duration(target_path), 3),
                "track_index": idx,
                "initial_title": title,
                "initial_artist": artist,
            })

    if not entries:
        raise SystemExit(f"No matching audio files >= {args.min_size_kb} KiB found under {local_root}")

    if args.cover:
        cover_replacement = Path(args.cover).expanduser().resolve()
    else:
        cover_replacement = make_synthetic_cover(out_dir / "cover_replacement.jpg")

    return {
        "source": f"local:{local_root}",
        "source_description": f"Stratified local sample from {local_root} (up to {args.per_format}/format, >= {args.min_size_kb} KiB)",
        "dataset_dir": str(out_dir),
        "cover_initial": None,
        "cover_initial_bytes": 0,
        "cover_replacement": str(cover_replacement),
        "cover_replacement_bytes": cover_replacement.stat().st_size,
        "formats": formats_present,
        "file_count": len(entries),
        "total_bytes": sum(e["size_bytes"] for e in entries),
        "files": entries,
    }


def main() -> int:
    ensure_mutagen()
    parser = argparse.ArgumentParser(description="Populate a real-world audio dataset for perf benchmarks.")
    parser.add_argument("--out", default=str(Path(tempfile.gettempdir()) / "tagsmith-perf-dataset"),
                        help="Output directory for dataset and manifest.json")
    parser.add_argument("--cache", default=str(Path(tempfile.gettempdir()) / "tagsmith-perf-cache"),
                        help="Download cache directory for public audio archive")
    parser.add_argument("--local", help="Use an existing local music directory instead of downloading public audio")
    parser.add_argument("--formats", default=",".join(DEFAULT_FORMATS),
                        help=f"Comma-separated formats (default: {','.join(DEFAULT_FORMATS)})")
    parser.add_argument("--tracks", type=int, default=9,
                        help="Public mode: number of album tracks to encode (1..9, default 9)")
    parser.add_argument("--per-format", type=int, default=10,
                        help="Local mode: max sampled files per format (default 10)")
    parser.add_argument("--min-size-kb", type=int, default=64,
                        help="Local mode: minimum file size in KiB (default 64)")
    parser.add_argument("--seed", type=int, default=42, help="Random seed for local sampling")
    parser.add_argument("--cover", help="Local mode: optional JPEG path for cover-replacement benchmark")
    parser.add_argument("--copy-local", action="store_true",
                        help="Local mode: copy sampled files into --out/files for container-local I/O")
    parser.add_argument("--force", action="store_true", help="Re-encode existing files in public mode")
    args = parser.parse_args()

    manifest = populate_local(args) if args.local else populate_public(args)
    manifest_path = Path(args.out).resolve() / "manifest.json"
    manifest_path.write_text(json.dumps(manifest, indent=2, ensure_ascii=False) + "\n", encoding="utf-8")

    # Print concise summary
    total_mb = manifest["total_bytes"] / (1024 * 1024)
    print(f"\nDataset ready: {manifest['file_count']} files, {total_mb:.1f} MiB -> {manifest_path}", file=sys.stderr)
    by_fmt: dict[str, list[int]] = defaultdict(list)
    for e in manifest["files"]:
        by_fmt[e["format"]].append(e["size_bytes"])
    for fmt in manifest["formats"]:
        sizes = by_fmt[fmt]
        avg_mb = (sum(sizes) / len(sizes)) / (1024 * 1024)
        tot_mb = sum(sizes) / (1024 * 1024)
        print(f"  {fmt:5s}: {len(sizes):2d} files, {tot_mb:6.1f} MiB total (avg {avg_mb:5.2f} MiB/file)", file=sys.stderr)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
