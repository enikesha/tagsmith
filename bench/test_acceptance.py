import hashlib
import json
from pathlib import Path
import shutil
import tempfile
import types
import unittest
from unittest.mock import patch

import acceptance as a
from ref.property_patch import patched_properties, property_differences, read_patch, storage_differences
from ref.storage import id3_records, represented_values


class AcceptanceChecks(unittest.TestCase):
    def setUp(self):
        self.temporary = tempfile.TemporaryDirectory()
        self.directory = Path(self.temporary.name)
        self.original = a.REPO / "t/fixtures/opus.opus"
        self.edited = self.directory / "edited.opus"
        shutil.copyfile(self.original, self.edited)

    def tearDown(self):
        self.temporary.cleanup()

    def alter_last_page(self, change):
        data = bytearray(self.original.read_bytes())
        offset, raw, laces, payload = list(a.ogg_pages(self.original))[-1]
        page = bytearray(raw)
        change(page)
        page[22:26] = a.crc(page).to_bytes(4, "little")
        data[offset:offset + len(page)] = page
        self.edited.write_bytes(data)

    def test_expected_rejection_requires_the_named_condition(self):
        for row in ({"ok": True}, {"ok": False, "error_type": "simple-error"},
                    {"ok": False, "error": "untyped error"}):
            result = types.SimpleNamespace(returncode=0, stdout=json.dumps(row).encode())
            with self.subTest(row=row), patch.object(a, "run", return_value=result):
                with self.assertRaises(AssertionError):
                    a.update(self.edited, [["COMPILATION", "0", "1"]], self.directory,
                             expected_error="unsupported-tag-update")
        row = {"ok": False, "error_type": "unsupported-tag-update", "error_key": "COMPILATION"}
        result = types.SimpleNamespace(returncode=0, stdout=json.dumps(row).encode())
        with patch.object(a, "run", return_value=result):
            self.assertEqual(row, a.update(self.edited, [["COMPILATION", "0", "1"]],
                                           self.directory, expected_error="unsupported-tag-update"))
            with self.assertRaises(AssertionError):
                a.update(self.edited, [["COMPILATION", "0", "1"]], self.directory)

    def test_existing_crc_and_same_file_preservation(self):
        for name in ["opus.opus", "vorbis.ogg", "flac.oga", "flac-cover.oga", "speex.spx"]:
            path = a.REPO / "t/fixtures" / name
            a.verify_preservation(path, path, [], "ogg")

    def test_payload_change_is_not_hidden_by_valid_crc(self):
        self.alter_last_page(lambda page: page.__setitem__(-1, page[-1] ^ 1))
        with self.assertRaisesRegex(AssertionError, "encoded"):
            a.verify_preservation(self.original, self.edited, [], "ogg")

    def test_granule_change_is_not_hidden_by_valid_crc(self):
        self.alter_last_page(lambda page: page.__setitem__(6, page[6] ^ 1))
        with self.assertRaisesRegex(AssertionError, "granules"):
            a.verify_preservation(self.original, self.edited, [], "ogg")

    def test_corrupt_crc_is_detected(self):
        data = bytearray(self.edited.read_bytes())
        data[-1] ^= 1
        self.edited.write_bytes(data)
        with self.assertRaisesRegex(AssertionError, "CRC"):
            a.ogg_layout(self.edited)

    def test_property_edits_cover_other_ogg_streams(self):
        before, after = [], []
        for serial in [71, 72]:
            for offset, raw, laces, payload in a.ogg_pages(self.original):
                page = bytearray(raw)
                page[14:18] = serial.to_bytes(4, "little")
                page[22:26] = a.crc(page).to_bytes(4, "little")
                before.append(bytes(page))
                edited = bytearray(bytes(page).replace("title=Tïtle".encode(), b"title=Other!"))
                self.assertEqual(len(page), len(edited))
                edited[22:26] = a.crc(edited).to_bytes(4, "little")
                after.append(bytes(edited))
        self.assertNotEqual(hashlib.sha256(b"".join(before)).digest(), hashlib.sha256(b"".join(after)).digest())
        source = self.directory / "mixed.opus"
        source.write_bytes(b"".join(before))
        self.edited.write_bytes(b"".join(after))
        a.verify_preservation(source, self.edited, [["TITLE", "Other!"]], "ogg")

    def test_legacy_title_edit_cannot_erase_artist(self):
        def frame(name, value):
            payload = bytes([3]) + value.encode()
            size = len(payload)
            encoded = bytes([(size >> shift) & 127 for shift in [21, 14, 7, 0]])
            return name.encode() + encoded + bytes(2) + payload
        def tag(frames):
            size = len(frames)
            return b"ID3" + bytes([4, 0, 0]) + bytes([(size >> shift) & 127 for shift in [21, 14, 7, 0]]) + frames
        title = frame("TIT2", "Old")
        artist = frame("TPE1", "Keep")
        old = {"id3": [tag(title + artist)], "v1": None, "ape": None}
        correct = dict(old, id3=[tag(artist)])
        a.verify_legacy_preservation(old, correct, [["TITLE"]])
        wrong = dict(old, id3=[tag(b"")])
        with self.assertRaisesRegex(AssertionError, "unrelated ID3"):
            a.verify_legacy_preservation(old, wrong, [["TITLE"]])
        with self.assertRaisesRegex(AssertionError, "deleted ID3"):
            a.verify_legacy_preservation(old, old, [["TITLE"]])

    def test_ape_tagged_edits_keep_audio_and_unlisted_records(self):
        def tag(**items):
            body = b"".join(len(v).to_bytes(4, "little") + bytes(4) + k.encode() + b"\0" + v for k, v in items.items())
            return body + b"APETAGEX" + b"".join(n.to_bytes(4, "little") for n in [2000, len(body) + 32, len(items), 0]) + bytes(8)
        audio = b"MP+\x07" + bytes(40)
        old, new = self.directory / "old.mpc", self.directory / "new.mpc"
        patch_ = [["TITLE", "New"]]

        def verify(before, after):
            old.write_bytes(before)
            new.write_bytes(after)
            a.verify_preservation(old, new, patch_, "mpc")
        verify(audio + tag(Title=b"Old", Artist=b"Keep"), audio + tag(Title=b"New", Artist=b"Keep"))
        verify(audio, audio + tag(TITLE=b"New"))
        for before, after in [(audio + tag(Artist=b"Keep"), audio + tag(Title=b"New")),
                              (audio, audio + tag(TITLE=b"New", Artist=b"Invented")),
                              (audio, audio[:-1] + tag(TITLE=b"New"))]:
            with self.subTest(after=after), self.assertRaises(AssertionError):
                verify(before, after)

    def test_storage_comparison_requires_representable_legacy_values(self):
        before = [("v1", {"TITLE": ["Old"], "ARTIST": ["Keep"]})]
        self.assertTrue(storage_differences(before, [("v1", {"ARTIST": ["Keep"]})],
                                            [["TITLE", "New"]], represented_values))
        self.assertFalse(storage_differences(before, [("v1", {"ARTIST": ["Keep"]})],
                                             [["TITLE", "日本語"]], represented_values))
        self.assertTrue(storage_differences(before, [("v1", {})],
                                            [["TITLE"]], represented_values))

    def test_v22_property_aliases_are_not_confused(self):
        for frame_id, key in [(b"TCP", "COMPILATION"), (b"TCR", "COPYRIGHT")]:
            payload = bytes([0]) + b"1"
            frame = frame_id + len(payload).to_bytes(3, "big") + payload
            tag = b"ID3" + bytes([2, 0, 0, 0, 0, 0, len(frame)]) + frame
            records, people = id3_records(tag)
            self.assertEqual(records[0][0], {key})

    def test_native_flac_is_preserved(self):
        path = a.REPO / "t/fixtures/flac-cover.flac"
        a.verify_preservation(path, path, [], "flac")

    def test_comment_parser_keeps_distinct_fields(self):
        fields = [b"TITLE=A", b" TITLE=B", b"TITLE =C", b"odd", b"EMPTY="]
        body = (1).to_bytes(4, "little") + b"v" + len(fields).to_bytes(4, "little")
        body += b"".join(len(field).to_bytes(4, "little") + field for field in fields)
        self.assertEqual(a.comment_fields(body), (b"v", fields, b""))
        with self.assertRaises(AssertionError):
            a.comment_fields(body[:-1])

    def test_decoder_addresses_are_not_semantic_changes(self):
        old = {"returncode": 0, "pcm_bytes": 100, "sha256": "same", "stderr": "[ogg @ 0x1234] warning"}
        new = dict(old, stderr="[ogg @ 0x5678] warning")
        self.assertEqual(a.seek_signature(old), a.seek_signature(new))
        self.assertEqual(a.seek_diagnostics(old, self.original), a.seek_diagnostics(new, self.edited))
        changed = dict(new, stderr="[ogg @ 0x5678] a new error")
        self.assertNotEqual(a.seek_diagnostics(old, self.original), a.seek_diagnostics(changed, self.edited))

    def test_seek_change_runs_cpp_control_and_still_fails(self):
        patch_data = [["TITLE", "Test"]]
        (self.directory / "patch.json").write_text(json.dumps(patch_data))
        def fake_seek(path, *args, **kwargs):
            return {"returncode": 0, "pcm_bytes": 100,
                    "sha256": "changed" if path == self.edited else "original", "stderr": ""}
        with patch.object(a, "seek", side_effect=fake_seek), patch.object(a, "run", return_value=types.SimpleNamespace(returncode=0)) as run:
            with self.assertRaisesRegex(AssertionError, "investigation required"):
                a.compare_seeks(self.original, self.edited, patch_data, 1, self.directory, self.original.parent)
            self.assertIn("--apply-patch", run.call_args.args[0])
            self.assertIn("@/case/patch.json", run.call_args.args[0])
        diagnostic = json.loads((self.directory / "seek-investigation.json").read_text())
        self.assertEqual(diagnostic[-1]["cpp"]["sha256"], "original")
        self.assertEqual(diagnostic[-1]["lisp"]["sha256"], "changed")

    def test_removed_warning_requires_matching_positive_controls(self):
        patch_data = [["TITLE", "Test"]]
        (self.directory / "patch.json").write_text(json.dumps(patch_data))
        def fake_seek(path, *args, **kwargs):
            return {"returncode": 0, "pcm_bytes": 100, "sha256": "same",
                    "stderr": "old warning" if path == self.original else ""}
        with patch.object(a, "seek", side_effect=fake_seek), patch.object(a, "run", return_value=types.SimpleNamespace(returncode=0)):
            rows = a.compare_seeks(self.original, self.edited, patch_data, 1, self.directory, self.original.parent)
            self.assertTrue(all(row["removed_decoder_warning"] for row in rows))
            self.assertTrue(all(row["original"]["stderr"] == "old warning" for row in rows))
        def bad_control(path, *args, **kwargs):
            value = fake_seek(path, *args, **kwargs)
            if path.name.startswith("cpp"):
                value["sha256"] = "different"
            return value
        with patch.object(a, "seek", side_effect=bad_control), patch.object(a, "run", return_value=types.SimpleNamespace(returncode=0)):
            with self.assertRaisesRegex(AssertionError, "investigation required"):
                a.compare_seeks(self.original, self.edited, patch_data, 1, self.directory, self.original.parent)

    def test_new_warning_fails_even_with_matching_cpp_and_pcm(self):
        patch_data = [["TITLE", "Test"]]
        (self.directory / "patch.json").write_text(json.dumps(patch_data))
        def fake_seek(path, *args, **kwargs):
            return {"returncode": 0, "pcm_bytes": 100, "sha256": "same",
                    "stderr": "" if path == self.original else "new warning"}
        with patch.object(a, "seek", side_effect=fake_seek), patch.object(a, "run", return_value=types.SimpleNamespace(returncode=0)):
            with self.assertRaisesRegex(AssertionError, "investigation required"):
                a.compare_seeks(self.original, self.edited, patch_data, 1, self.directory, self.original.parent)

    def test_approved_distinct_serial_growth_diagnostic_requires_matching_controls(self):
        patch_data = [["COMMENT", "界x" * 35000]]
        fields = [b"COMMENT=" + ("界x" * 35000).encode()]
        layout = {"streams": [
            {"serial": 71, "codec": "flac", "comment": (b"vendor", fields, b"")},
            {"serial": 72, "codec": "flac", "comment": (b"vendor", fields, b"")},
        ]}
        result = {"returncode": 0, "pcm_bytes": 100, "sha256": "same", "stderr": ""}
        warned = dict(result, stderr="[in#0 @ 0x1234] failed to create or replace stream")
        row = dict(cpp=dict(warned), sequential_original=result, sequential_lisp=result,
                   sequential_cpp=result)
        with patch.object(a, "ogg_layout", return_value=layout), \
             patch.object(a, "ffmpeg_version", return_value="8.1.1"):
            self.assertEqual(
                a.qualified_chain_diagnostic(self.original, self.edited, patch_data,
                                             result, warned, row),
                "distinct-serial-large-comment-growth")
        row["cpp"] = dict(warned, sha256="different")
        with patch.object(a, "ogg_layout", return_value=layout), \
             patch.object(a, "ffmpeg_version", return_value="8.1.1"):
            self.assertIsNone(
                a.qualified_chain_diagnostic(self.original, self.edited, patch_data,
                                             result, warned, row))
        row["cpp"] = dict(warned)
        with patch.object(a, "ogg_layout", return_value=layout), \
             patch.object(a, "ffmpeg_version", return_value="8.1.2"):
            self.assertIsNone(
                a.qualified_chain_diagnostic(self.original, self.edited, patch_data,
                                             result, warned, row))

    def test_approved_growth_diagnostic_is_recorded_as_a_qualification(self):
        patch_data = [["COMMENT", "界x" * 35000]]
        (self.directory / "patch.json").write_text(json.dumps(patch_data))
        fields = [b"COMMENT=" + ("界x" * 35000).encode()]
        layout = {"streams": [
            {"serial": 71, "codec": "flac", "comment": (b"vendor", fields, b"")},
            {"serial": 72, "codec": "flac", "comment": (b"vendor", fields, b"")},
        ]}
        original = {"returncode": 0, "pcm_bytes": 100, "sha256": "same", "stderr": ""}
        diagnostic = "[in#0 @ 0x1234] failed to create or replace stream"
        warned = dict(original, stderr=diagnostic)

        def fake_seek(path, position, seconds, directory, label, sequential=False):
            if sequential:
                return dict(original)
            return dict(original) if path == self.original else dict(warned)

        with patch.object(a, "seek", side_effect=fake_seek), \
             patch.object(a, "ogg_layout", return_value=layout), \
             patch.object(a, "ffmpeg_version", return_value="8.1.1"), \
             patch.object(a, "run", return_value=types.SimpleNamespace(returncode=0)):
            rows = a.compare_seeks(self.original, self.edited, patch_data, 1,
                                   self.directory, self.original.parent)
        self.assertEqual(len(rows), 6)
        self.assertTrue(all(row["qualified_decoder_diagnostic"] ==
                            "distinct-serial-large-comment-growth" for row in rows))

    def test_approved_reused_serial_removal_is_narrowly_qualified(self):
        patch_data = [["TITLE"], ["GENRE"], ["COMMENT"], ["TAGSMITH_ACCEPTANCE"]]
        fields = [b"COMMENT=" + ("界x" * 35000).encode()]
        before_layout = {"streams": [
            {"serial": 71, "codec": "flac", "comment": (b"vendor", fields, b"")},
            {"serial": 71, "codec": "flac", "comment": (b"vendor", fields, b"")},
        ]}
        after_layout = {"streams": [
            {"serial": 71, "codec": "flac", "comment": (b"vendor", [], b"")},
            {"serial": 71, "codec": "flac", "comment": (b"vendor", [], b"")},
        ]}
        result = {"returncode": 0, "pcm_bytes": 100, "sha256": "same", "stderr": ""}
        warned = dict(result, stderr="[in#0/ogg @ 0x1234] read_timestamp() failed in the middle")
        row = dict(cpp=dict(warned), sequential_original=result, sequential_lisp=result,
                   sequential_cpp=result)
        with patch.object(a, "ogg_layout", side_effect=[before_layout, after_layout]), \
             patch.object(a, "ffmpeg_version", return_value="8.1.1"):
            self.assertEqual(
                a.qualified_chain_diagnostic(self.original, self.edited, patch_data,
                                             result, warned, row),
                "reused-serial-comment-removal-seek-warning")

    def test_chained_and_multiplexed_fixture_manifests(self):
        for path in a.make_layout_fixtures(self.directory / "layouts"):
            a.verify_preservation(path, path, [], "ogg")
            self.assertGreater(len(a.ogg_layout(path)["streams"]), 1)

    def test_matching_cpp_change_does_not_excuse_lisp_change(self):
        patch_data = [["TITLE", "Test"]]
        (self.directory / "patch.json").write_text(json.dumps(patch_data))
        def fake_seek(path, *args, **kwargs):
            return {"returncode": 0, "pcm_bytes": 100,
                    "sha256": "original" if path == self.original else "changed", "stderr": ""}
        with patch.object(a, "seek", side_effect=fake_seek), patch.object(a, "run", return_value=types.SimpleNamespace(returncode=0)):
            with self.assertRaisesRegex(AssertionError, "investigation required"):
                a.compare_seeks(self.original, self.edited, patch_data, 1, self.directory, self.original.parent)

    def test_empty_baseline_needs_independent_positive_control(self):
        patch_data = [["TITLE", "Test"]]
        (self.directory / "patch.json").write_text(json.dumps(patch_data))
        def fake_seek(path, *args, **kwargs):
            sequential = bool(args[-1]) if args and isinstance(args[-1], bool) else False
            return {"returncode": 0, "pcm_bytes": 100 if sequential else 0,
                    "sha256": "correct" if sequential else "empty", "stderr": ""}
        with patch.object(a, "seek", side_effect=fake_seek), patch.object(a, "run", return_value=types.SimpleNamespace(returncode=0)):
            with patch.object(a, "seek_flac", side_effect=AssertionError("no independent decoder")):
                with self.assertRaisesRegex(AssertionError, "no independent decoder"):
                    a.compare_seeks(self.original, self.edited, patch_data, 1, self.directory, self.original.parent)
            positive = {"returncode": 0, "pcm_bytes": 100, "sha256": "correct", "stderr": ""}
            with patch.object(a, "seek_flac", return_value=positive):
                rows = a.compare_seeks(self.original, self.edited, patch_data, 1, self.directory, self.original.parent)
                self.assertTrue(all(row["ffmpeg_baseline_unusable"] for row in rows))
                self.assertTrue(all(row["libflac_lisp"]["pcm_bytes"] > 0 for row in rows))

    def test_patch_file_avoids_argument_size_limit(self):
        data = [["COMMENT", "界x" * 35000]]
        path = self.directory / "patch.json"
        path.write_text(json.dumps(data, ensure_ascii=False))
        self.assertGreater(path.stat().st_size, 131072)
        self.assertEqual(read_patch("@" + str(path)), data)

    def test_reference_property_patch_preserves_order_and_unedited_keys(self):
        original = {"TITLE": ["Before"], "ARTIST": ["Keep"]}
        expected = patched_properties(original, [["TITLE", "First", "Second"], ["COMMENT"]])
        self.assertEqual(expected, {"TITLE": ["First", "Second"], "ARTIST": ["Keep"]})
        self.assertEqual(original["TITLE"], ["Before"])
        self.assertTrue(property_differences(expected, dict(expected, TITLE=["Second", "First"])))

    def test_property_reference_fallback_is_not_used_for_mismatches(self):
        with patch.object(a, "run", return_value=types.SimpleNamespace(returncode=1)) as run:
            with self.assertRaisesRegex(AssertionError, "property comparison failed"):
                a.compare_properties(self.original, self.edited, self.directory)
            self.assertEqual(run.call_count, 1)
        with patch.object(a, "run", side_effect=[types.SimpleNamespace(returncode=2), types.SimpleNamespace(returncode=0)]) as run:
            self.assertIn("mutagen", a.compare_properties(self.original, self.edited, self.directory))
            self.assertEqual(run.call_count, 2)
            self.assertIn("mutagen-reference:latest", run.call_args.args[0])

    def test_long_harness_is_not_in_normal_asdf_suite(self):
        system = (a.REPO / "tagsmith.asd").read_text()
        self.assertNotIn("acceptance.py", system)
        self.assertNotIn("probe-update", system)
        self.assertNotIn("public_corpus", system)


if __name__ == "__main__":
    unittest.main()
