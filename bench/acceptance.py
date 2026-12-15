import argparse
import hashlib
import json
import os
import re
from pathlib import Path
import shutil
import struct
import subprocess

REPO = Path(__file__).resolve().parents[1]
from ref.storage import (comment_fields, crc, digest_file, flac_layout, ogg_layout, ogg_pages,
                         verify_legacy_preservation, verify_preservation)


def run(command, log, **kwargs):
    result = subprocess.run(command, capture_output=True, timeout=600, **kwargs)
    Path(log).write_bytes(result.stdout + b"\nSTDERR\n" + result.stderr)
    return result


def lisp_string(value):
    return '"' + value.replace("\\", "\\\\").replace('"', '\\"') + '"'


def update(path, patch, directory, portable=False, expected_error=None):
    entries = " ".join("(" + " ".join(lisp_string(s) for s in entry) + ")" for entry in patch)
    job = "(" + lisp_string(str(path)) + " (" + entries + "))\n"
    env = dict(os.environ)
    env["XDG_CACHE_HOME"] = str(directory.parents[1] / ("cache-streams" if portable else "cache-native"))
    if portable:
        env["TAGSMITH_PORTABLE_IO"] = "1"
    else:
        env.pop("TAGSMITH_PORTABLE_IO", None)
    result = run(["sbcl", "--script", str(REPO / "bench/probe-update.lisp")],
                 directory / "lisp.log", input=job.encode(), env=env)
    assert result.returncode == 0, "Lisp process failed"
    rows = [json.loads(line) for line in result.stdout.decode().splitlines() if line.startswith("{")]
    assert len(rows) == 1, rows
    row = rows[0]
    if expected_error is not None:
        assert not row["ok"] and row.get("error_type") == expected_error, rows
        return row
    assert row["ok"], rows
    for phase in ["before", "after"]:
        if isinstance(row[phase], list):
            row[phase] = dict(zip(row[phase][::2], row[phase][1::2]))
        row[phase]["tags"] = row[phase]["tags"] or {}
    expected = dict(row["before"]["tags"])
    for key, *values in patch:
        if values:
            expected[key] = values
        else:
            expected.pop(key, None)
    assert expected == row["after"]["tags"], "logical patch result"
    return row


def decode_full(path, directory):
    digest = directory / "decoded.sha256"
    frames = directory / "decoded.frames"
    result = run(["ffmpeg", "-v", "error", "-nostdin", "-threads", "1", "-i", str(path),
                  "-map", "0:a:0", "-c:a", "pcm_s32le", "-f", "hash", "-hash", "sha256", str(digest),
                  "-map", "0:a:0", "-c:a", "pcm_s32le", "-f", "framehash", "-hash", "sha256", str(frames)],
                 directory / "decode.log")
    assert result.returncode == 0, "full decode failed"
    sizes = [int(line.split(",")[4]) for line in frames.read_text().splitlines()
             if line and not line.startswith("#")]
    assert sizes and sum(sizes) > 0, "empty full decode"
    return {"sha256": digest.read_text().strip(), "pcm_bytes": sum(sizes)}


def seek(path, position, seconds, directory, label, sequential=False):
    command = ["ffmpeg", "-v", "error", "-nostdin", "-threads", "1"]
    if not sequential:
        command += ["-ss", f"{position:.6f}"]
    command += ["-i", str(path)]
    if sequential:
        command += ["-ss", f"{position:.6f}"]
    command += ["-map", "0:a:0", "-t", f"{seconds:.6f}", "-c:a", "pcm_s32le", "-f", "s32le", "-"]
    result = run(command, directory / (label + ".log"))
    return {"returncode": result.returncode, "pcm_bytes": len(result.stdout),
            "sha256": hashlib.sha256(result.stdout).hexdigest(),
            "stderr": result.stderr.decode(errors="replace")}


def seek_flac(path, position, seconds, directory, label):
    probe = run(["ffprobe", "-v", "error", "-select_streams", "a:0", "-show_entries",
                 "stream=codec_name,sample_rate,channels,bits_per_raw_sample", "-of", "json", str(path)],
                directory / (label + "-probe.log"))
    assert probe.returncode == 0, "could not inspect independent seek input"
    info = json.loads(probe.stdout)["streams"][0]
    assert info["codec_name"] == "flac", "unusable FFmpeg baseline requires an independent decoder"
    rate = int(info["sample_rate"])
    bits = int(info["bits_per_raw_sample"])
    assert bits in {8, 16, 24, 32}, "unverified raw FLAC sample packing"
    start = round(round(position, 6) * rate)
    count = max(1, round(round(seconds, 6) * rate))
    command = ["flac", "--decode", "--stdout", "--silent", "--force-raw-format",
               "--endian=little", "--sign=signed", "--skip=" + str(start), "--until=+" + str(count)]
    with path.open("rb") as stream:
        if stream.read(4) == b"OggS":
            command.append("--ogg")
    result = run(command + [str(path)], directory / (label + ".log"))
    assert result.returncode == 0 and result.stdout, "independent FLAC seek failed"
    width = bits // 8
    assert len(result.stdout) % width == 0, "partial raw sample"
    pcm = b"".join(struct.pack("<i", int.from_bytes(result.stdout[at:at + width], "little", signed=True) << (32 - bits))
                   for at in range(0, len(result.stdout), width))
    return {"returncode": 0, "pcm_bytes": len(pcm), "sha256": hashlib.sha256(pcm).hexdigest(),
            "stderr": result.stderr.decode(errors="replace")}


def taglib_docker_image():
    return os.environ.get("TAGLIB_DOCKER_IMAGE", "taglib-reference:2.3.2")


def reference(command, directory, originals):
    return ["docker", "run", "--rm", "--network", "none", "--entrypoint", "python3",
            "-v", str(REPO) + ":/repo:ro", "-v", str(originals) + ":/originals:ro",
            "-v", str(directory) + ":/case", taglib_docker_image(),
            "/repo/bench/ref/taglib_prebuilt.py"] + command


def compare_properties(before, after, directory):
    verify = reference(["--verify-patch", "/originals/" + before.name,
                        "/case/" + after.name, "@/case/patch.json"], directory, before.parent)
    result = run(verify, directory / "cpp-properties.log")
    engine = "TagLib C++"
    if result.returncode == 2:
        alternative = list(verify)
        alternative[alternative.index("python3")] = "python"
        alternative[alternative.index(taglib_docker_image())] = os.environ.get("MUTAGEN_DOCKER_IMAGE", "mutagen-reference:latest")
        alternative[alternative.index("/repo/bench/ref/taglib_prebuilt.py")] = "/repo/bench/ref/mutagen_properties.py"
        alternative.remove("--verify-patch")
        result = run(alternative, directory / "mutagen-properties.log")
        engine = "mutagen; C++ could not read original"
    assert result.returncode == 0, "independent logical property comparison failed"
    return engine


def seek_signature(result):
    return result["returncode"], result["pcm_bytes"], result["sha256"]


def seek_diagnostics(result, path):
    return re.sub(r"0x[0-9a-fA-F]+", "ADDRESS", result["stderr"]).replace(str(path), "<input>")


def ffmpeg_version():
    result = subprocess.run(["ffmpeg", "-version"], capture_output=True, text=True, timeout=30)
    assert result.returncode == 0, "could not determine FFmpeg version"
    match = re.match(r"ffmpeg version (\S+)", result.stdout)
    assert match, "unrecognized FFmpeg version output"
    return match.group(1)


def qualified_chain_diagnostic(before, after, patch, old, new, row):
    distinct_growth = patch == [["COMMENT", "界x" * 35000]]
    reused_removal = patch == [["TITLE"], ["GENRE"], ["COMMENT"], ["TAGSMITH_ACCEPTANCE"]]
    if not (distinct_growth or reused_removal):
        return None
    if before.read_bytes()[:4] != b"OggS" or after.read_bytes()[:4] != b"OggS":
        return None
    old_layout = ogg_layout(before)
    new_layout = ogg_layout(after)
    old_streams, new_streams = old_layout["streams"], new_layout["streams"]
    if len(old_streams) != 2 or len(new_streams) != 2:
        return None
    if any(stream["codec"] != "flac" for stream in old_streams + new_streams):
        return None
    old_serials = [stream["serial"] for stream in old_streams]
    new_serials = [stream["serial"] for stream in new_streams]
    if old_serials != new_serials:
        return None
    comment_value = ("界x" * 35000).encode()

    def comment_values(stream):
        return [field.split(b"=", 1)[1] for field in stream["comment"][1]
                if b"=" in field and field.split(b"=", 1)[0].upper() == b"COMMENT"]

    if distinct_growth:
        if len(set(old_serials)) != 2 or any(
                comment_value not in comment_values(stream) for stream in new_streams):
            return None
        diagnostic = "failed to create or replace stream"
        qualification = "distinct-serial-large-comment-growth"
    else:
        if len(set(old_serials)) != 1:
            return None
        if any(comment_value not in comment_values(stream) for stream in old_streams):
            return None
        if any(comment_values(stream) for stream in new_streams):
            return None
        diagnostic = "read_timestamp() failed in the middle"
        qualification = "reused-serial-comment-removal-seek-warning"

    if ffmpeg_version() != "8.1.1":
        return None
    old_diagnostics = seek_diagnostics(old, before)
    new_diagnostics = seek_diagnostics(new, after)
    if old_diagnostics or not new_diagnostics.rstrip().endswith(diagnostic) or len(new_diagnostics.splitlines()) != 1:
        return None
    cpp_diagnostics = seek_diagnostics(row["cpp"], after)
    if cpp_diagnostics != new_diagnostics:
        return None
    expected = seek_signature(row["sequential_original"])
    if expected[0] != 0 or expected[1] <= 0:
        return None
    for result in [old, new, row["cpp"], row["sequential_lisp"], row["sequential_cpp"]]:
        if seek_signature(result) != expected:
            return None
    return qualification


def compare_seeks(before, after, patch, duration, directory, originals):
    assert json.loads((directory / "patch.json").read_text()) == patch, "C++ patch differs"
    positions = sorted({0.0, min(0.1, duration / 10), duration * 0.25, duration * 0.5,
                        duration * 0.9, max(0, duration - 0.2)})
    cpp = directory / ("cpp" + after.suffix)
    rows = []
    for index, position in enumerate(positions):
        seconds = min(1.0, max(0.01, duration - position))
        old = seek(before, position, seconds, directory, f"seek-{index}-original")
        new = seek(after, position, seconds, directory, f"seek-{index}-lisp")
        row = {"position": position, "seconds": seconds, "original": old, "lisp": new}
        baseline_unusable = bool(old["returncode"] or not old["pcm_bytes"])
        mismatch = seek_signature(old) != seek_signature(new)
        if mismatch or baseline_unusable or old["stderr"] or new["stderr"]:
            if not cpp.exists():
                shutil.copyfile(before, cpp)
                result = run(reference(["--apply-patch", "/case/" + cpp.name, "@/case/patch.json"],
                                       directory, originals), directory / "cpp-save.log")
                assert result.returncode == 0, "TagLib C++ control save failed; investigate"
            row["cpp"] = seek(cpp, position, seconds, directory, f"seek-{index}-cpp")
            row["sequential_original"] = seek(before, position, seconds, directory, f"seek-{index}-sequential-original", True)
            row["sequential_lisp"] = seek(after, position, seconds, directory, f"seek-{index}-sequential-lisp", True)
            row["sequential_cpp"] = seek(cpp, position, seconds, directory, f"seek-{index}-sequential-cpp", True)
            row["decoder_warning"] = bool(old["stderr"] or new["stderr"])
            mismatch = mismatch or seek_signature(row["sequential_original"]) != seek_signature(row["sequential_lisp"])
            old_diagnostics = seek_diagnostics(old, before)
            new_diagnostics = seek_diagnostics(new, after)
            if old_diagnostics and not new_diagnostics:
                row["removed_decoder_warning"] = True
                expected = seek_signature(row["sequential_original"])
                mismatch = mismatch or expected[0] != 0 or expected[1] <= 0
                for key in ["original", "lisp", "cpp", "sequential_lisp", "sequential_cpp"]:
                    mismatch = mismatch or seek_signature(row[key]) != expected
            else:
                if old_diagnostics != new_diagnostics:
                    qualification = qualified_chain_diagnostic(before, after, patch, old, new, row)
                    if qualification:
                        row["qualified_decoder_diagnostic"] = qualification
                    else:
                        mismatch = True
            if baseline_unusable:
                row["ffmpeg_baseline_unusable"] = True
                row["libflac_original"] = seek_flac(before, position, seconds, directory, f"seek-{index}-libflac-original")
                row["libflac_lisp"] = seek_flac(after, position, seconds, directory, f"seek-{index}-libflac-lisp")
                row["libflac_cpp"] = seek_flac(cpp, position, seconds, directory, f"seek-{index}-libflac-cpp")
                expected = seek_signature(row["sequential_original"])
                assert expected[0] == 0 and expected[1] > 0, "no usable sequential baseline"
                for key in ["libflac_original", "libflac_lisp", "libflac_cpp"]:
                    mismatch = mismatch or seek_signature(row[key]) != expected
            rows.append(row)
            (directory / "seek-investigation.json").write_text(json.dumps(rows, indent=2))
            if mismatch:
                raise AssertionError("seek changed or baseline failed; C++ control captured, investigation required")
        else:
            rows.append(row)
    return rows


def make_layout_fixtures(directory):
    directory.mkdir()
    def serial_pages(name, serial):
        result = []
        for offset, raw, laces, data in ogg_pages(REPO / "t/fixtures" / name):
            page = bytearray(raw)
            page[14:18] = serial.to_bytes(4, "little")
            page[22:26] = crc(page).to_bytes(4, "little")
            result.append(bytes(page))
        return result
    first = serial_pages("flac.oga", 71)
    later = serial_pages("flac-two.oga", 72)
    reused = serial_pages("flac-two.oga", 71)
    vorbis = serial_pages("vorbis.ogg", 71)
    opus = serial_pages("opus.opus", 72)
    mixed = []
    for index in range(max(len(vorbis), len(opus))):
        for pages in [vorbis, opus]:
            if index < len(pages):
                mixed.append(pages[index])
    layouts = {"chain.oga": first + later, "chain-reused.oga": first + reused, "multiplex.ogg": mixed}
    paths = []
    for name, pages in layouts.items():
        path = directory / name
        path.write_bytes(b"".join(pages))
        paths.append(path)
    return paths


def main():
    if not __debug__:
        raise RuntimeError("Acceptance assertions require Python without -O")
    parser = argparse.ArgumentParser()
    parser.add_argument("--corpus", type=Path, required=True)
    parser.add_argument("--out", type=Path, required=True)
    parser.add_argument("--portable", action="store_true")
    parser.add_argument("--fixtures", action="store_true")
    parser.add_argument("--native-seeks", action="store_true")
    parser.add_argument("--limit", type=int)
    args = parser.parse_args()
    args.corpus = args.corpus.resolve()
    args.out = args.out.resolve()
    args.out.mkdir(parents=True, exist_ok=True)
    assert not (args.out / "results.json").exists(), "use a new output directory"
    manifest = json.loads((args.corpus / "manifest.json").read_text())
    records = manifest["files"][:args.limit] if args.limit is not None else manifest["files"]
    inputs = [(r["local"], args.corpus / "originals" / r["local"], r["sha256"]) for r in records]
    if args.fixtures:
        for name in ["flac.oga", "flac-cover.oga", "opus.opus", "speex.spx", "vorbis.ogg"]:
            source = REPO / "t/fixtures" / name
            inputs.append(("fixture-" + name, source, digest_file(source)))
        for source in make_layout_fixtures(args.out / "layout-fixtures"):
            inputs.append(("fixture-" + source.name, source, digest_file(source)))
    results = []
    patches = [
        ("small", [["TITLE", "Acceptance 日本語 🎵"], ["GENRE", "Ambient", "Electronic"],
                   ["TAGSMITH_ACCEPTANCE", "First", "Second"]]),
        ("grow", [["COMMENT", "界x" * 35000]]),
        ("remove", [["TITLE"], ["GENRE"], ["COMMENT"], ["TAGSMITH_ACCEPTANCE"]])]
    for name, original, original_digest in inputs:
        assert digest_file(original) == original_digest, "original digest differs from manifest"
        baseline = args.out / (name + "-baseline")
        baseline.mkdir()
        decoded = decode_full(original, baseline)
        previous = original
        for label, patch in patches:
            directory = args.out / (name + "-" + label)
            directory.mkdir()
            edited = directory / ("edited" + original.suffix)
            shutil.copyfile(previous, edited)
            (directory / "patch.json").write_text(json.dumps(patch, ensure_ascii=False))
            row = {"file": name, "phase": label, "input": str(previous)}
            try:
                observation = update(edited, patch, directory, args.portable)
                row["update"] = {k: v for k, v in observation.items() if k not in {"before", "after"}}
                before, after = observation["before"], observation["after"]
                for key in ["container", "codec", "sample_rate", "channels", "duration", "pictures"]:
                    assert before[key] == after[key], "changed audio property " + key
                verify_preservation(previous, edited, patch, after["container"])
                assert decode_full(edited, directory) == decoded, "full decoded audio changed"
                row["property_reference"] = compare_properties(previous, edited, directory)
                row["seeks"] = (compare_seeks(previous, edited, patch, after["duration"], directory, previous.parent)
                                if after["container"] == "ogg" or args.native_seeks else [])
                inode = edited.stat().st_ino
                digest = digest_file(edited)
                noop = directory / "noop"
                noop.mkdir()
                repeated = update(edited, patch, noop, args.portable)
                assert not repeated.get("changed", False), "satisfied patch published"
                assert digest_file(edited) == digest and edited.stat().st_ino == inode, "no-op changed bytes/inode"
                row["ok"] = True
            except Exception as error:
                row.update(ok=False, error=str(error))
            results.append(row)
            print("PASS" if row["ok"] else "FAIL", name, label, row.get("error", ""), flush=True)
            (args.out / "results.json").write_text(json.dumps(results, ensure_ascii=False, indent=2))
            if not row["ok"]:
                raise SystemExit(1)
            previous = edited
        assert digest_file(original) == original_digest, "original changed during acceptance"
    warnings = sum(bool(s.get("decoder_warning")) for r in results for s in r["seeks"])
    qualified = sum(bool(s.get("qualified_decoder_diagnostic")) for r in results for s in r["seeks"])
    print("SUMMARY", len(results), "edit cases passed;", sum(len(r["seeks"]) for r in results),
          "seek comparisons;", warnings, "decoder-warning comparisons retained;",
          qualified, "compatibility-qualified comparisons", flush=True)


if __name__ == "__main__":
    main()
