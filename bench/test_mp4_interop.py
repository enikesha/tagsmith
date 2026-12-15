import unittest
from mp4_interop import cases, classify_reference_result, replace_typed
from ref.property_patch import property_differences as differences
from ref.storage import (mp4_atom_bytes as atom_bytes, mp4_atoms as atoms,
                         mp4_media_hashes as media_hashes)


class MP4InteropTests(unittest.TestCase):
    def test_exact_ordered_values_required(self):
        expected = {"COMPILATION": ["0", "1"]}
        for actual in ({"COMPILATION": ["0"]}, {"COMPILATION": ["1"]},
                       {"COMPILATION": ["1", "0"]}, {}):
            with self.subTest(actual=actual):
                self.assertTrue(differences(expected, actual))
        self.assertEqual({}, differences(expected, expected))

    def test_high_bpm_is_not_a_passing_truncation(self):
        for value in ("0", "-1", "32767"):
            self.assertTrue(differences({"BPM": ["65535"]}, {"BPM": [value]}))

    def test_bpm_qualification_keeps_mismatch_and_requires_correct_mutagen(self):
        for value in ("32768", "65535"):
            expected = {"BPM": [value]}
            mismatch = differences(expected, {"BPM": ["0"]})
            record = {"kind": "public", "expected": expected,
                      "references": {"cpp": {"values": {"BPM": ["0"]}, "differences": mismatch},
                                     "mutagen": {"values": expected, "differences": {}}}}
            self.assertEqual("qualified", classify_reference_result(record))
            self.assertEqual(mismatch, record["references"]["cpp"]["differences"])
            self.assertIn("qualification", record)
            record["references"]["mutagen"]["differences"] = mismatch
            self.assertEqual("failed", classify_reference_result(record))

    def test_qualification_is_not_a_general_mismatch_waiver(self):
        for kind, expected, actual in (
                ("diagnostic", {"BPM": ["65535"]}, {"BPM": ["0"]}),
                ("public", {"BPM": ["32767"]}, {"BPM": ["0"]}),
                ("public", {"BPM": ["65535"]}, {"BPM": ["-1"]}),
                ("public", {"COMPILATION": ["0", "1"]}, {"COMPILATION": ["0"]})):
            with self.subTest(kind=kind, expected=expected, actual=actual):
                record = {"kind": kind, "expected": expected,
                          "references": {"cpp": {"values": actual,
                                                 "differences": differences(expected, actual)},
                                         "mutagen": {"values": expected, "differences": {}}}}
                self.assertEqual("failed", classify_reference_result(record))

    def test_reference_errors_are_not_qualifications(self):
        record = {"kind": "public", "expected": {"BPM": ["65535"]},
                  "references": {"cpp": {"error": "cannot read", "values": {"BPM": ["0"]},
                                         "differences": {}},
                                 "mutagen": {"differences": {}}}}
        self.assertEqual("failed", classify_reference_result(record))

    def test_public_cases_cover_both_boolean_orders_and_numeric_boundary(self):
        patches = [patch for _, patch in cases()]
        for value in ("32767", "32768", "65535"):
            self.assertIn([["BPM", value]], patches)
        for key in ("COMPILATION", "GAPLESSPLAYBACK"):
            self.assertIn([[key, "0", "1"]], patches)
            self.assertIn([[key, "1", "0"]], patches)

    def test_diagnostic_controls_preserve_media_and_other_items(self):
        keep = atom_bytes(b"priv", b"keep")
        original = (atom_bytes(b"mdat", b"audio") +
                    atom_bytes(b"moov", atom_bytes(b"udta",
                        atom_bytes(b"meta", bytes(4) + atom_bytes(b"ilst", keep)))))
        for separate in (False, True):
            changed = replace_typed(original, b"cpil", [b"\x00", b"\x01"], separate=separate)
            self.assertEqual(media_hashes(original), media_hashes(changed))
            self.assertIn(keep, changed)
            movie = list(atoms(changed))[1][1]
            udta = list(atoms(movie))[0][1]
            meta = list(atoms(udta))[0][1]
            ilst = list(atoms(meta[4:]))[0][1]
            items = [payload for name, payload, _ in atoms(ilst) if name == b"cpil"]
            self.assertEqual(2 if separate else 1, len(items))
            data = [payload for item in items for name, payload, _ in atoms(item)
                    if name == b"data"]
            self.assertEqual([bytes([0]), bytes([1])], [payload[8:] for payload in data])

    def test_atom_walker_accepts_extended_and_terminal_zero_sizes(self):
        ordinary = atom_bytes(b"free", b"padding")
        extended = bytes([0, 0, 0, 1]) + b"moov" + (19).to_bytes(8, "big") + b"abc"
        terminal = bytes(4) + b"mdat" + b"audio"
        self.assertEqual([(b"free", b"padding", ordinary), (b"moov", b"abc", extended),
                          (b"mdat", b"audio", terminal)],
                         list(atoms(ordinary + extended + terminal)))

    def test_controls_refuse_nonterminal_movies(self):
        with self.assertRaisesRegex(ValueError, "terminal moov"):
            replace_typed(atom_bytes(b"moov", b"") + atom_bytes(b"mdat", b"audio"),
                          b"tmpo", [bytes(2)])

    def test_atom_walker_refuses_bad_boundaries(self):
        for data in (b"x", atom_bytes(b"free", b"")[:-1],
                     b"\x00\x00\x00\x01free" + bytes(7)):
            with self.subTest(data=data):
                with self.assertRaises(ValueError):
                    list(atoms(data))


if __name__ == "__main__":
    unittest.main()
