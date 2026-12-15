import argparse
import json
from pathlib import Path
import sys
import tempfile
import shutil
import taglib
from storage import (ape_tagged, ape_tagged_layout, flac_layout, isolate_ogg_streams, ogg_pages,
                     represented_values)
from property_patch import (merge_sources, patched_properties, property_differences, read_patch,
                            storage_differences, value_summary)


def read_file(path):
    try:
        with taglib.File(str(path)) as file:
            return {"path": str(path), "ok": True, "tags": {key: [value_summary(value) for value in values] for key, values in file.tags.items()}, "duration": file.length, "sample_rate": file.sampleRate, "channels": file.channels, "unsupported": file.unsupported}
    except Exception as error:
        return {"path": str(path), "ok": False, "error": str(error)}


def isolated_property_sources(layout):
    audio = (Path(__file__).resolve().parents[2] / "t/fixtures/mp3-mono-bare.mp3").read_bytes()
    sources = [("native", "native.flac", layout["metadata"])] if layout["metadata"] else []
    sources += [("id3", f"id3-{index}.mp3", data + audio) for index, data in enumerate(layout["id3"])]
    sources += [(kind, name, audio + data) for kind, name, data in
                [("ape1" if layout["ape_bytes"] and int.from_bytes(layout["ape_bytes"][-24:-20], "little") == 1000 else "ape",
                  "ape.mp3", layout["ape_bytes"]), ("v1", "v1.mp3", layout["v1"])] if data is not None]
    snapshots = []
    with tempfile.TemporaryDirectory() as directory:
        for kind, name, data in sources:
            isolated = Path(directory) / name
            isolated.write_bytes(data)
            with taglib.File(str(isolated)) as file:
                snapshots.append((kind, file.tags))
    return snapshots


def ape_tagged_property_sources(path):
    sources = isolated_property_sources(ape_tagged_layout(path))
    ape = [source for source in sources if source[0].startswith("ape")] or [("ape", {})]
    return ape + [source for source in sources if not source[0].startswith("ape")]


def property_sources(path):
    with open(path, "rb") as stream:
        magic = stream.read(4)
    if magic == b"fLaC" or magic[:3] == b"ID3" and Path(path).suffix.lower() == ".flac":
        return isolated_property_sources(flac_layout(path))
    if ape_tagged(path):
        return ape_tagged_property_sources(path)
    if magic == b"OggS":
        snapshots = []
        with tempfile.TemporaryDirectory() as directory:
            for isolated in isolate_ogg_streams(path, directory):
                with taglib.File(str(isolated)) as file:
                    snapshots.append(("ogg", file.tags))
        return snapshots
    with taglib.File(path) as file:
        return [("primary", file.tags)]


def apply_patch(path, patch):
    with open(path, "rb") as stream:
        ogg = stream.read(4) == b"OggS"
    if ogg:
        active = set()
        count = 0
        for offset, raw, laces, data in ogg_pages(path):
            serial = int.from_bytes(raw[14:18], "little")
            if raw[5] & 2:
                if active:
                    raise ValueError("C++ same-patch control for multiplexed streams is unavailable")
                active.add(serial)
                count += 1
            if raw[5] & 4:
                active.discard(serial)
        if count > 1:
            with tempfile.TemporaryDirectory() as directory:
                paths = isolate_ogg_streams(path, directory)
                if len(paths) != count:
                    raise ValueError("C++ same-patch control cannot rewrite unknown chains")
                for isolated in paths:
                    apply_patch(str(isolated), patch)
                with open(path, "wb") as target:
                    for isolated in paths:
                        with isolated.open("rb") as source:
                            shutil.copyfileobj(source, target, 256 * 1024)
            return
    with taglib.File(path) as file:
        for entry in patch:
            if entry[1:]:
                file.tags[entry[0]] = entry[1:]
            else:
                file.tags.pop(entry[0], None)
        rejected = file.save()
    if rejected:
        raise ValueError("C++ rejected keys: " + repr(sorted(rejected)))


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("paths", nargs="*")
    parser.add_argument("--cases", type=Path)
    parser.add_argument("--verify-patch", nargs=3, metavar=("BEFORE", "AFTER", "PATCH_JSON"))
    parser.add_argument("--apply-patch", nargs=2, metavar=("COPY", "PATCH_JSON"))
    arguments = parser.parse_args()
    if arguments.apply_patch:
        path, patch = arguments.apply_patch
        apply_patch(path, read_patch(patch))
        print(json.dumps({"path": path, "saved": True}, ensure_ascii=False))
        return 0
    if arguments.verify_patch:
        before, after, patch = arguments.verify_patch
        try:
            original_sources = property_sources(before)
            patch_data = read_patch(patch)
            expected = patched_properties(merge_sources(original_sources), patch_data)
        except OSError as error:
            print(json.dumps({"before": before, "ok": False, "original_unreadable": True, "error": str(error)}))
            return 2
        updated_sources = property_sources(after)
        actual = merge_sources(updated_sources)
        mismatches = property_differences(expected, actual)
        stored = storage_differences(original_sources, updated_sources, patch_data, represented_values)
        if stored:
            mismatches["stored_copies"] = stored
        print(json.dumps({"before": before, "after": after, "ok": not mismatches, "mismatches": mismatches}, ensure_ascii=False))
        return 1 if mismatches else 0
    paths = sorted(arguments.cases.glob("*.*")) if arguments.cases else [Path(path) for path in arguments.paths]
    if not paths:
        paths = [Path(line.rstrip("\n")) for line in sys.stdin]
    for path in paths:
        print(json.dumps(read_file(path), ensure_ascii=False), flush=True)


if __name__ == "__main__":
    sys.exit(main())
