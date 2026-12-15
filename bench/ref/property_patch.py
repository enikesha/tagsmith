import hashlib
import json
from pathlib import Path


def value_summary(value):
    if len(value) <= 256:
        return value
    return {"length": len(value), "sha256": hashlib.sha256(value.encode("utf-8")).hexdigest()}


def read_patch(value):
    return json.loads(Path(value[1:]).read_text() if value.startswith("@") else value)


def patched_properties(tags, patch):
    expected = dict(tags)
    for key, *values in patch:
        if values:
            expected[key] = values
        else:
            expected.pop(key, None)
    return expected


def merge_sources(sources):
    merged = {}
    for kind, tags in sources:
        for key, values in tags.items():
            if values:
                merged.setdefault(key, values)
    return merged


def storage_differences(before, after, patch, represented_values):
    if len(before) != len(after):
        return {"storages": {"before": len(before), "after": len(after)}}
    mismatches = {}
    changed = {entry[0] for entry in patch}
    for index, ((kind, old), (new_kind, new)) in enumerate(zip(before, after)):
        if kind != new_kind:
            mismatches[str(index)] = {"storage_kind": [kind, new_kind]}
            continue
        differences = property_differences({k: v for k, v in old.items() if k not in changed},
                                          {k: v for k, v in new.items() if k not in changed})
        for key, *values in patch:
            if key not in old and key not in new:
                continue
            actual = new.get(key, [])
            expected = represented_values(kind, key, values, patched_properties(old, patch))
            if actual != expected:
                differences[key] = {"expected": expected, "actual": actual}
        if differences:
            mismatches[str(index)] = differences
    return mismatches


def property_differences(expected, actual):
    return {key: {"expected": [value_summary(v) for v in expected.get(key, [])],
                  "actual": [value_summary(v) for v in actual.get(key, [])]}
            for key in expected.keys() | actual.keys()
            if expected.get(key, []) != actual.get(key, [])}
