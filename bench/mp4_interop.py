import argparse
import json
import os
from pathlib import Path
import subprocess
import sys
from ref.property_patch import property_differences
from ref.storage import (mp4_atom_bytes as atom_bytes, mp4_atoms as atoms,
                         mp4_media_hashes as media_hashes)

REPO = Path(__file__).resolve().parents[1]
FIELDS = {"BPM": "tmpo", "COMPILATION": "cpil", "GAPLESSPLAYBACK": "pgap"}


def cases():
    rows = [(f"bpm-{value}", [["BPM", str(value)]]) for value in (32767, 32768, 65535)]
    for key in ("COMPILATION", "GAPLESSPLAYBACK"):
        for values in (["1"], ["0", "1"], ["1", "0"]):
            rows.append((key.lower() + "-" + "".join(values), [[key, *values]]))
    return rows


def reader(engine, directory):
    if engine == "cpp":
        import taglib
        for path in sorted(directory.glob("*.m4a")):
            try:
                with taglib.File(str(path)) as file:
                    values = {key: file.tags.get(key) for key in FIELDS}
                    unsupported = file.unsupported
                print(json.dumps({"name": path.name, "values": values,
                                  "unsupported": unsupported}))
            except Exception as error:
                print(json.dumps({"name": path.name, "error": str(error)}))
    else:
        import mutagen
        from mutagen.mp4 import MP4
        for path in sorted(directory.glob("*.m4a")):
            try:
                file = MP4(path)
                values = {}
                for key, atom in FIELDS.items():
                    value = file.tags.get(atom)
                    values[key] = (None if value is None else
                                   [str(int(value))] if isinstance(value, bool) else
                                   [str(v) for v in value])
                print(json.dumps({"name": path.name, "values": values,
                                  "version": mutagen.version_string}))
            except Exception as error:
                print(json.dumps({"name": path.name, "error": str(error)}))


def read_references(directory):
    rows = {}
    for engine, executable, image in (
            ("cpp", "python3", os.environ.get("TAGLIB_DOCKER_IMAGE", "taglib-reference:2.3.2")),
            ("mutagen", "python", os.environ.get("MUTAGEN_DOCKER_IMAGE", "mutagen-reference:latest"))):
        command = ["docker", "run", "--rm", "--network", "none", "--entrypoint", executable,
                   "-v", str(REPO) + ":/repo:ro", "-v", str(directory) + ":/cases:ro",
                   image, "/repo/bench/mp4_interop.py", "--reader", engine, "--out", "/cases"]
        result = subprocess.run(command, capture_output=True, text=True, timeout=120)
        (directory / (engine + ".log")).write_text(result.stdout + "\nSTDERR\n" + result.stderr)
        if result.returncode:
            raise RuntimeError(engine + " reader failed; see " + str(directory / (engine + ".log")))
        rows[engine] = {row["name"]: row for line in result.stdout.splitlines()
                        if line.startswith("{") for row in [json.loads(line)]}
    return rows


def replace_typed(data, type_, payloads, indicator=21, separate=False):
    found = 0

    def walk(body):
        nonlocal found
        result = []
        for name, payload, raw in atoms(body):
            if name in (b"moov", b"udta", b"trak"):
                raw = atom_bytes(name, walk(payload))
            elif name == b"meta":
                if payload[:4] != bytes(4):
                    raise ValueError("control requires full-box metadata")
                raw = atom_bytes(name, payload[:4] + walk(payload[4:]))
            elif name == b"ilst":
                children = [raw for name, _, raw in atoms(payload) if name != type_]
                values = [atom_bytes(b"data", indicator.to_bytes(4, "big") + bytes(4) + value)
                          for value in payloads]
                children += ([atom_bytes(type_, value) for value in values] if separate else
                             [atom_bytes(type_, b"".join(values))])
                raw = atom_bytes(name, b"".join(children))
                found += 1
            result.append(raw)
        return b"".join(result)

    if list(atoms(data))[-1][0] != b"moov":
        raise ValueError("diagnostic controls require terminal moov")
    result = walk(data)
    if found != 1:
        raise ValueError("diagnostic controls require one ilst")
    return result


def classify_reference_result(record):
    rows = record["references"]
    if all(not row.get("error") and not row["differences"] for row in rows.values()):
        return "passed"
    expected = record["expected"]
    cpp, mutagen = rows["cpp"], rows["mutagen"]
    if (record["kind"] == "public" and
            expected in ({"BPM": ["32768"]}, {"BPM": ["65535"]}) and
            not cpp.get("error") and cpp.get("values", {}).get("BPM") == ["0"] and
            not mutagen.get("error") and not mutagen["differences"] and
            cpp["differences"] == property_differences(expected, {"BPM": ["0"]})):
        record["qualification"] = "TagLib C++ 2.0.2 signed-short BPM parsing"
        return "qualified"
    return "failed"


def run_probe(out, portable):
    from acceptance import update

    out.mkdir(parents=True, exist_ok=False)
    original = (REPO / "t/fixtures/aac.m4a").read_bytes()
    media = media_hashes(original)
    if not media:
        raise ValueError("fixture has no media")
    records = []
    for name, patch in cases():
        directory = out / name
        directory.mkdir()
        path = out / (name + ".m4a")
        path.write_bytes(original)
        if patch[0][0] in ("COMPILATION", "GAPLESSPLAYBACK") and len(patch[0]) > 2:
            before = (path.read_bytes(), path.stat().st_ino)
            row = update(path, [["TITLE", "Do not publish"], *patch], directory, portable,
                         expected_error="unsupported-tag-update")
            if row.get("error_key") != patch[0][0]:
                raise AssertionError("incorrect rejected key: " + name)
            if before != (path.read_bytes(), path.stat().st_ino):
                raise AssertionError("rejected boolean patch changed the source: " + name)
            records.append({"name": path.name, "kind": "public-rejection", "status": "passed",
                            "rejection": row, "bytes_inode_preserved": True})
            continue
        row = update(path, patch, directory, portable)
        if media_hashes(path.read_bytes()) != media:
            raise AssertionError("media changed: " + name)
        before = (path.read_bytes(), path.stat().st_ino)
        noop = directory / "noop"
        noop.mkdir()
        repeated = update(path, patch, noop, portable)
        if repeated.get("changed") or before != (path.read_bytes(), path.stat().st_ino):
            raise AssertionError("satisfied patch published: " + name)
        records.append({"name": path.name, "kind": "public",
                        "expected": {entry[0]: entry[1:] for entry in patch},
                        "lisp": row["after"]["tags"], "media_preserved": True,
                        "noop_bytes_inode_preserved": True})

    for indicator, width in ((21, 2), (21, 3), (21, 4), (21, 8), (0, 2), (0, 4), (22, 2)):
        name = f"control-bpm-type-{indicator}-width-{width}.m4a"
        data = replace_typed(original, b"tmpo", [int(65535).to_bytes(width, "big")], indicator)
        (out / name).write_bytes(data)
        records.append({"name": name, "kind": "diagnostic",
                        "expected": {"BPM": ["65535"]}})
    for key, type_ in (("COMPILATION", b"cpil"), ("GAPLESSPLAYBACK", b"pgap")):
        for values in ((0, 1), (1, 0)):
            name = f"control-{key.lower()}-separate-{values[0]}{values[1]}.m4a"
            data = replace_typed(original, type_, [bytes([v]) for v in values], separate=True)
            (out / name).write_bytes(data)
            records.append({"name": name, "kind": "diagnostic",
                            "expected": {key: [str(v) for v in values]}})

    for record in records:
        if media_hashes((out / record["name"]).read_bytes()) != media:
            raise AssertionError("control media changed")
    (out / "pending.json").write_text(json.dumps(records, indent=2))
    references = read_references(out)
    for record in records:
        if record["kind"] == "public-rejection":
            continue
        record["references"] = {}
        for engine, rows in references.items():
            row = rows[record["name"]]
            record["references"][engine] = {
                **row, "differences": property_differences(
                    record["expected"],
                    {key: row.get("values", {}).get(key) or [] for key in record["expected"]})}
        record["status"] = classify_reference_result(record)
    public = [row for row in records if row["kind"].startswith("public")]
    summary = {"portable": portable,
               "public_passed": sum(row["status"] == "passed" for row in public),
               "public_qualified": sum(row["status"] == "qualified" for row in public),
               "public_failed": sum(row["status"] == "failed" for row in public),
               "diagnostic_failed": sum(row["status"] == "failed" for row in records
                                        if row["kind"] == "diagnostic"), "cases": records}
    (out / "results.json").write_text(json.dumps(summary, indent=2))
    print(json.dumps({key: value for key, value in summary.items() if key != "cases"}))
    return 0 if not summary["public_failed"] else 1


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--out", type=Path, required=True)
    parser.add_argument("--portable", action="store_true")
    parser.add_argument("--reader", choices=("cpp", "mutagen"))
    args = parser.parse_args()
    if not __debug__:
        parser.error("Python optimization disables acceptance assertions")
    if args.reader:
        reader(args.reader, args.out)
        return 0
    return run_probe(args.out.resolve(), args.portable)


if __name__ == "__main__":
    sys.exit(main())
