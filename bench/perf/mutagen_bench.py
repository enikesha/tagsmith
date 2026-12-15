#!/usr/bin/env python3
"""Native Python Mutagen performance benchmark harness.

Usage:
  python bench/perf/mutagen_bench.py --op <OP> --list <TSV> [--warmup-list <TSV>]
                                     [--rounds N] [--warmup W] [--cover <JPEG>]
"""

from __future__ import annotations

import argparse
import base64
import json
from pathlib import Path
import struct
import sys
import time

import mutagen
from mutagen.apev2 import APEBinaryValue
from mutagen.asf import ASFByteArrayAttribute, ASFUnicodeAttribute
from mutagen.flac import Picture
from mutagen.id3 import (
    APIC, COMM, TALB, TCON, TDRC, TIT2, TPE1, TPE2, TPOS, TRCK,
)
from mutagen.mp4 import MP4Cover


def load_tsv(path: str) -> list[dict]:
    entries = []
    with open(path, encoding="utf-8") as fh:
        for line in fh:
            line = line.rstrip("\n")
            if not line:
                continue
            parts = line.split("\t")
            entries.append({
                "path": parts[0],
                "format": parts[1],
                "track": parts[2] if len(parts) > 2 else "1",
                "title": parts[3] if len(parts) > 3 else "",
                "artist": parts[4] if len(parts) > 4 else "",
            })
    return entries


def pack_asf_picture(jpeg_bytes: bytes) -> bytes:
    mime_u16 = "image/jpeg".encode("utf-16-le") + b"\x00\x00"
    desc_u16 = b"\x00\x00"
    return struct.pack("<BI", 3, len(jpeg_bytes)) + mime_u16 + desc_u16 + jpeg_bytes


def unpack_asf_picture(raw: bytes) -> bytes:
    # 1 byte pic_type + 4 bytes data_len + UTF-16LE NUL-terminated mime + UTF-16LE NUL-terminated desc + data
    data_len = struct.unpack_from("<I", raw, 1)[0]
    pos = 5
    for _ in range(2):
        while pos + 1 < len(raw):
            if raw[pos] == 0 and raw[pos + 1] == 0:
                pos += 2
                break
            pos += 2
    return raw[pos : pos + data_len]


def extract_picture_bytes(audio, fmt: str) -> bytes:
    if fmt == "flac":
        if audio.pictures:
            return bytes(audio.pictures[0].data)
    elif fmt in ("mp3", "wav", "aiff"):
        if audio.tags:
            for key, frame in audio.tags.items():
                if key.startswith("APIC"):
                    return bytes(frame.data)
    elif fmt == "m4a":
        if audio.tags and "covr" in audio.tags and audio.tags["covr"]:
            return bytes(audio.tags["covr"][0])
    elif fmt in ("ogg", "opus"):
        if audio.tags and "metadata_block_picture" in audio.tags:
            b64 = audio.tags["metadata_block_picture"][0]
            pic = Picture(base64.b64decode(b64))
            return bytes(pic.data)
    elif fmt == "wv":
        if audio.tags:
            for key in ("Cover Art (Front)", "cover art (front)"):
                if key in audio.tags:
                    raw = bytes(audio.tags[key].value)
                    nul = raw.find(b"\x00")
                    return raw[nul + 1 :] if nul >= 0 else raw
    elif fmt == "wma":
        if audio.tags and "WM/Picture" in audio.tags:
            raw = bytes(audio.tags["WM/Picture"][0].value)
            return unpack_asf_picture(raw)
    raise ValueError(f"No embedded picture found in {fmt}")


def apply_small_edit(audio, fmt: str, title: str) -> None:
    new_title = f"Edited — {title}"
    comment = "Updated in small-edit perf benchmark"
    if audio.tags is None:
        audio.add_tags()
    tags = audio.tags
    if fmt in ("flac", "ogg", "opus"):
        tags["TITLE"] = [new_title]
        tags["COMMENT"] = [comment]
    elif fmt in ("mp3", "wav", "aiff"):
        tags.delall("TIT2")
        tags.add(TIT2(encoding=3, text=[new_title]))
        tags.delall("COMM")
        tags.add(COMM(encoding=3, lang="eng", desc="", text=[comment]))
    elif fmt == "m4a":
        tags["\xa9nam"] = [new_title]
        tags["\xa9cmt"] = [comment]
    elif fmt == "wv":
        tags["Title"] = new_title
        tags["Comment"] = comment
    elif fmt == "wma":
        tags["Title"] = [ASFUnicodeAttribute(new_title)]
        tags["Description"] = [ASFUnicodeAttribute(comment)]
    else:
        raise ValueError(f"Unsupported format: {fmt}")


def apply_batch_edit(audio, fmt: str, track: str, title: str) -> None:
    new_title = f"Remastered — {title}"
    artist = "Jan Morgenstern"
    album = "Sintel (10th Anniversary Collector's Edition)"
    albumartist = "Jan Morgenstern"
    date = "2020"
    genres = ["Soundtrack", "Orchestral"]
    comment = "Batch-tagged with Picard-style metadata update"
    if audio.tags is None:
        audio.add_tags()
    tags = audio.tags
    if fmt in ("flac", "ogg", "opus"):
        tags["TITLE"] = [new_title]
        tags["ARTIST"] = [artist]
        tags["ALBUM"] = [album]
        tags["ALBUMARTIST"] = [albumartist]
        tags["DATE"] = [date]
        tags["GENRE"] = genres
        tags["TRACKNUMBER"] = [track]
        tags["DISCNUMBER"] = ["1"]
        tags["COMMENT"] = [comment]
        if "LABEL" in tags:
            del tags["LABEL"]
    elif fmt in ("mp3", "wav", "aiff"):
        tags.delall("TIT2")
        tags.add(TIT2(encoding=3, text=[new_title]))
        tags.delall("TPE1")
        tags.add(TPE1(encoding=3, text=[artist]))
        tags.delall("TALB")
        tags.add(TALB(encoding=3, text=[album]))
        tags.delall("TPE2")
        tags.add(TPE2(encoding=3, text=[albumartist]))
        tags.delall("TDRC")
        tags.add(TDRC(encoding=3, text=[date]))
        tags.delall("TCON")
        tags.add(TCON(encoding=3, text=genres))
        tags.delall("TRCK")
        tags.add(TRCK(encoding=3, text=[track]))
        tags.delall("TPOS")
        tags.add(TPOS(encoding=3, text=["1"]))
        tags.delall("COMM")
        tags.add(COMM(encoding=3, lang="eng", desc="", text=[comment]))
        tags.delall("TPUB")
    elif fmt == "m4a":
        tags["\xa9nam"] = [new_title]
        tags["\xa9ART"] = [artist]
        tags["\xa9alb"] = [album]
        tags["aART"] = [albumartist]
        tags["\xa9day"] = [date]
        tags["\xa9gen"] = genres
        tags["trkn"] = [(int(track), 0)]
        tags["disk"] = [(1, 0)]
        tags["\xa9cmt"] = [comment]
        if "----:com.apple.iTunes:LABEL" in tags:
            del tags["----:com.apple.iTunes:LABEL"]
    elif fmt == "wv":
        tags["Title"] = new_title
        tags["Artist"] = artist
        tags["Album"] = album
        tags["Album Artist"] = albumartist
        tags["Year"] = date
        tags["Genre"] = genres
        tags["Track"] = track
        tags["Disc"] = "1"
        tags["Comment"] = comment
        if "Label" in tags:
            del tags["Label"]
    elif fmt == "wma":
        tags["Title"] = [ASFUnicodeAttribute(new_title)]
        tags["Author"] = [ASFUnicodeAttribute(artist)]
        tags["WM/AlbumTitle"] = [ASFUnicodeAttribute(album)]
        tags["WM/AlbumArtist"] = [ASFUnicodeAttribute(albumartist)]
        tags["WM/Year"] = [ASFUnicodeAttribute(date)]
        tags["WM/Genre"] = [ASFUnicodeAttribute(g) for g in genres]
        tags["WM/TrackNumber"] = [ASFUnicodeAttribute(track)]
        tags["WM/PartOfSet"] = [ASFUnicodeAttribute("1")]
        tags["Description"] = [ASFUnicodeAttribute(comment)]
        if "WM/Publisher" in tags:
            del tags["WM/Publisher"]
    else:
        raise ValueError(f"Unsupported format: {fmt}")


def apply_noop_edit(audio, fmt: str, title: str, artist: str) -> None:
    if audio.tags is None:
        audio.add_tags()
    tags = audio.tags
    if fmt in ("flac", "ogg", "opus"):
        tags["TITLE"] = [title]
        tags["ARTIST"] = [artist]
    elif fmt in ("mp3", "wav", "aiff"):
        tags.delall("TIT2")
        tags.add(TIT2(encoding=3, text=[title]))
        tags.delall("TPE1")
        tags.add(TPE1(encoding=3, text=[artist]))
    elif fmt == "m4a":
        tags["\xa9nam"] = [title]
        tags["\xa9ART"] = [artist]
    elif fmt == "wv":
        tags["Title"] = title
        tags["Artist"] = artist
    elif fmt == "wma":
        tags["Title"] = [ASFUnicodeAttribute(title)]
        tags["Author"] = [ASFUnicodeAttribute(artist)]
    else:
        raise ValueError(f"Unsupported format: {fmt}")


def apply_cover_edit(audio, fmt: str, cover_bytes: bytes, cover_b64: str) -> None:
    if audio.tags is None:
        audio.add_tags()
    if fmt == "flac":
        audio.clear_pictures()
        pic = Picture()
        pic.type = 3
        pic.mime = "image/jpeg"
        pic.desc = ""
        pic.data = cover_bytes
        audio.add_picture(pic)
    elif fmt in ("mp3", "wav", "aiff"):
        audio.tags.delall("APIC")
        audio.tags.add(APIC(encoding=3, mime="image/jpeg", type=3, desc="", data=cover_bytes))
    elif fmt == "m4a":
        audio.tags["covr"] = [MP4Cover(cover_bytes, imageformat=MP4Cover.FORMAT_JPEG)]
    elif fmt in ("ogg", "opus"):
        audio.tags["METADATA_BLOCK_PICTURE"] = [cover_b64]
    elif fmt == "wv":
        audio.tags["Cover Art (Front)"] = APEBinaryValue(b"cover.jpg\x00" + cover_bytes)
    elif fmt == "wma":
        audio.tags["WM/Picture"] = [ASFByteArrayAttribute(pack_asf_picture(cover_bytes))]
    else:
        raise ValueError(f"Unsupported format: {fmt}")


def run_one(op: str, entry: dict, cover_bytes: bytes | None, cover_b64: str | None) -> int:
    path = entry["path"]
    fmt = entry["format"]
    if op == "read_meta":
        audio = mutagen.File(path)
        if audio is None:
            raise ValueError("mutagen.File returned None")
        _ = getattr(audio.info, "length", 0)
        _ = getattr(audio.info, "sample_rate", 0)
        _ = getattr(audio.info, "channels", 0)
        _ = getattr(audio.info, "bitrate", 0)
        if audio.tags is None:
            return 0
        count = 0
        for _k, _v in audio.tags.items():
            count += 1
        return count
    if op == "read_artwork":
        audio = mutagen.File(path)
        if audio is None:
            raise ValueError("mutagen.File returned None")
        data = extract_picture_bytes(audio, fmt)
        if not data:
            raise ValueError("Empty picture data")
        return len(data)
    if op == "write_small":
        audio = mutagen.File(path)
        if audio is None:
            raise ValueError("mutagen.File returned None")
        apply_small_edit(audio, fmt, entry["title"])
        audio.save()
        return 1
    if op == "write_batch":
        audio = mutagen.File(path)
        if audio is None:
            raise ValueError("mutagen.File returned None")
        apply_batch_edit(audio, fmt, entry["track"], entry["title"])
        audio.save()
        return 1
    if op == "write_noop":
        audio = mutagen.File(path)
        if audio is None:
            raise ValueError("mutagen.File returned None")
        apply_noop_edit(audio, fmt, entry["title"], entry["artist"])
        audio.save()
        return 1
    if op == "write_cover":
        assert cover_bytes is not None and cover_b64 is not None
        audio = mutagen.File(path)
        if audio is None:
            raise ValueError("mutagen.File returned None")
        apply_cover_edit(audio, fmt, cover_bytes, cover_b64)
        audio.save()
        return 1
    raise ValueError(f"Unknown op: {op}")


def main() -> int:
    parser = argparse.ArgumentParser()
    parser.add_argument("--op", required=True)
    parser.add_argument("--list", required=True)
    parser.add_argument("--warmup-list")
    parser.add_argument("--rounds", type=int, default=1)
    parser.add_argument("--warmup", type=int, default=0)
    parser.add_argument("--cover")
    args = parser.parse_args()

    cover_bytes = None
    cover_b64 = None
    if args.cover:
        cover_bytes = Path(args.cover).read_bytes()
        pic = Picture()
        pic.type = 3
        pic.mime = "image/jpeg"
        pic.desc = ""
        pic.data = cover_bytes
        cover_b64 = base64.b64encode(pic.write()).decode("ascii")

    entries = load_tsv(args.list)
    warmup_entries = load_tsv(args.warmup_list) if args.warmup_list else []

    for e in warmup_entries:
        try:
            run_one(args.op, e, cover_bytes, cover_b64)
        except Exception:
            pass
    for _ in range(args.warmup):
        for e in entries:
            try:
                run_one(args.op, e, cover_bytes, cover_b64)
            except Exception:
                pass

    out = sys.stdout
    for r in range(args.rounds):
        for e in entries:
            ok = True
            metric = 0
            err = None
            t0 = time.perf_counter_ns()
            try:
                metric = run_one(args.op, e, cover_bytes, cover_b64)
            except Exception as exc:
                ok = False
                err = str(exc)
            ns = time.perf_counter_ns() - t0
            row = {
                "round": r,
                "path": e["path"],
                "format": e["format"],
                "ok": ok,
                "ns": ns,
                "metric": metric,
            }
            if err is not None:
                row["error"] = err
            out.write(json.dumps(row, ensure_ascii=False) + "\n")
        out.flush()
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
