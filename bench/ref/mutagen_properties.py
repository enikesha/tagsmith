import argparse
import json
from io import BytesIO
from pathlib import Path
import tempfile
import mutagen
from mutagen.apev2 import APEv2, APETextValue
from mutagen.flac import FLAC
from mutagen.id3 import ID3
from property_patch import (merge_sources, patched_properties, property_differences, read_patch,
                            storage_differences)
from storage import (ID3_PROPERTY_KEYS, ape_tagged, ape_tagged_layout, described_property, flac_layout, isolate_ogg_streams,
                     represented_values)


def properties(path):
    file = mutagen.File(path)
    if file is None or file.tags is None:
        raise ValueError("reference cannot read tags: " + path)
    return {key.upper(): list(values) for key, values in file.tags.items()}


def id3_properties(tags):
    properties = {}
    def add(key, values):
        if key:
            current = properties.setdefault(key, [])
            for value in values:
                value = str(value)
                if value and value not in current:
                    current.append(value)
            if not current:
                properties.pop(key, None)
    for frame in tags.values():
        name = frame.FrameID
        key = ID3_PROPERTY_KEYS.get(name)
        if name == "TXXX":
            add(described_property(frame.desc), frame.text)
        elif name in ["COMM", "USLT"]:
            base = "COMMENT" if name == "COMM" else "LYRICS"
            value = frame.text
            add(base + (":" + frame.desc.upper() if frame.desc else ""),
                [value] if isinstance(value, str) else value)
        elif name == "WXXX":
            add("URL", [frame.url])
        elif name == "UFID" and frame.owner == "http://musicbrainz.org":
            add("MUSICBRAINZ_TRACKID", [frame.data.decode("latin1")])
        elif name in ["TIPL", "TMCL"]:
            roles = {"PRODUCER": "PRODUCER", "ENGINEER": "ENGINEER", "ARRANGER": "ARRANGER",
                     "DJ-MIX": "DJMIXER", "MIX": "MIXER"}
            for role, value in frame.people:
                add("PERFORMER:" + role.upper() if name == "TMCL" else roles.get(role.upper()), [value])
        elif key:
            add(key, frame.genres if name == "TCON" else [frame.url] if name.startswith("W") else frame.text)
    return properties


def legacy_property_sources(layout):
    sources = []
    sources += [("id3", id3_properties(ID3(BytesIO(data), load_v1=False))) for data in layout["id3"]]
    audio = (Path(__file__).resolve().parents[2] / "t/fixtures/mp3-mono-bare.mp3").read_bytes()
    if layout["ape_bytes"] is not None:
        data = layout["ape_bytes"]
        values = APEv2(BytesIO(audio + data))
        tags = {}
        for key, value in values.items():
            if isinstance(value, APETextValue):
                key = described_property(key)
                key = {"TRACK": "TRACKNUMBER", "DISC": "DISCNUMBER", "YEAR": "DATE",
                       "MIXARTIST": "REMIXER"}.get(key, key)
                tags.setdefault(key, []).extend(v for v in value if v not in tags.get(key, []))
        sources.append(("ape1" if int.from_bytes(data[-24:-20], "little") == 1000 else "ape", tags))
    if layout["v1"] is not None:
        sources.append(("v1", id3_properties(ID3(BytesIO(audio + layout["v1"])))))
    return sources


def property_sources(path):
    with open(path, "rb") as stream:
        magic = stream.read(4)
    if magic == b"fLaC" or magic[:3] == b"ID3" and Path(path).suffix.lower() == ".flac":
        layout = flac_layout(path)
        sources = [("native", {key.upper(): list(values) for key, values in
                                (FLAC(BytesIO(layout["metadata"])).tags or {}).items()})]
        return sources + legacy_property_sources(layout)
    if ape_tagged(path):
        sources = legacy_property_sources(ape_tagged_layout(path))
        ape = [source for source in sources if source[0].startswith("ape")] or [("ape", {})]
        return ape + [source for source in sources if not source[0].startswith("ape")]
    if magic == b"OggS":
        with tempfile.TemporaryDirectory() as directory:
            return [("ogg", properties(str(isolated))) for isolated in isolate_ogg_streams(path, directory)]
    return [("primary", properties(path))]


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("before")
    parser.add_argument("after")
    parser.add_argument("patch")
    args = parser.parse_args()
    before, after = property_sources(args.before), property_sources(args.after)
    patch = read_patch(args.patch)
    expected = patched_properties(merge_sources(before), patch)
    mismatches = property_differences(expected, merge_sources(after))
    stored = storage_differences(before, after, patch, represented_values)
    if stored:
        mismatches["stored_copies"] = stored
    print(json.dumps({"reference": "mutagen", "ok": not mismatches, "mismatches": mismatches}, ensure_ascii=False))
    return 1 if mismatches else 0


if __name__ == "__main__":
    raise SystemExit(main())
