import json
from pathlib import Path
import shutil
import subprocess
import tempfile
import unittest
from unittest.mock import patch

import public_corpus as pc


class PublicCorpusUnitTests(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.root = Path(self.tmp.name)

    def tearDown(self):
        self.tmp.cleanup()

    def test_resolve_suites(self):
        defaults = [s.name for s in pc.resolve_suites(None, [])]
        self.assertEqual(defaults, ["taglib", "mutagen", "flac-rfc9639"])
        self.assertEqual(pc.resolve_suites(None, [self.root]), [])
        all_names = [s.name for s in pc.resolve_suites(["all"], [])]
        self.assertEqual(all_names, list(pc.SUITES.keys()))
        self.assertEqual([s.name for s in pc.resolve_suites(["taglib", "taglib"], [])], ["taglib"])
        with self.assertRaises(ValueError):
            pc.resolve_suites(["nonexistent"], [])

    def test_discover_files_filters_docs_symlinks_and_limit(self):
        data = self.root / "tests/data"
        data.mkdir(parents=True)
        (data / "a.flac").write_bytes(b"fLaC")
        (data / "b.mp3").write_bytes(b"ID3")
        (data / "notes.md").write_text("ignore me")
        (data / "README").write_text("ignore me")
        (data / "cover.jpg").write_bytes(b"\xff\xd8")
        (data / "link.flac").symlink_to(data / "a.flac")
        git_dir = data / ".git"
        git_dir.mkdir()
        (git_dir / "packed.flac").write_bytes(b"fLaC")

        found = pc.discover_files(self.root, ("tests/data",))
        self.assertEqual([p.name for p in found], ["a.flac", "b.mp3"])

        found_limited = pc.discover_files(self.root, ("tests/data",), limit=1)
        self.assertEqual([p.name for p in found_limited], ["a.flac"])

        found_all = pc.discover_files(self.root, ("tests/data",), all_files=True)
        self.assertIn("notes.md", [p.name for p in found_all])
        self.assertIn("cover.jpg", [p.name for p in found_all])
        self.assertNotIn("link.flac", [p.name for p in found_all])
        self.assertNotIn("packed.flac", [p.name for p in found_all])

    def test_shallow_sparse_clone_against_local_git_repo(self):
        origin = self.root / "origin-repo"
        origin.mkdir()
        subprocess.run(["git", "init", "-q", str(origin)], check=True)
        subprocess.run(["git", "-C", str(origin), "config", "user.email", "test@example.com"], check=True)
        subprocess.run(["git", "-C", str(origin), "config", "user.name", "Test"], check=True)
        (origin / "src").mkdir()
        (origin / "src/code.c").write_text("int main(){return 0;}\n")
        (origin / "tests/data").mkdir(parents=True)
        (origin / "tests/data/sample.flac").write_bytes(b"fLaC")
        subprocess.run(["git", "-C", str(origin), "add", "."], check=True)
        subprocess.run(["git", "-C", str(origin), "commit", "-q", "-m", "init"], check=True)

        suite = pc.SuiteSpec(
            name="local-test",
            url=origin.as_uri(),
            sparse_paths=("tests/data",),
            description="local test repo",
        )
        cache = self.root / "cache"
        target, sha = pc.clone_or_update_suite(suite, cache)
        self.assertIsNotNone(sha)
        self.assertTrue((target / "tests/data/sample.flac").exists())
        self.assertFalse((target / "src/code.c").exists())

        # Offline reuse works once cached.
        target2, sha2 = pc.clone_or_update_suite(suite, cache, offline=True)
        self.assertEqual(target, target2)
        self.assertEqual(sha, sha2)

        # Missing suite in offline mode fails cleanly.
        missing = pc.SuiteSpec(name="missing", url=origin.as_uri(), sparse_paths=(), description="")
        with self.assertRaisesRegex(RuntimeError, "offline"):
            pc.clone_or_update_suite(missing, cache, offline=True)

    def test_refusal_mutation_is_classified_as_hard_failure(self):
        fixture = pc.REPO / "t/fixtures/flac-16-44.flac"
        out_dir = self.root / "out"
        out_dir.mkdir()

        def mutating_refusal(jobs, out, *, log_name, portable=False):
            copy_path = jobs[0][0]
            copy_path.write_bytes(b"corrupted")
            return [{"path": str(copy_path), "ok": False, "error_type": "unsupported-tag-update", "error": "refused"}]

        with patch.object(pc, "run_lisp_update_batch", side_effect=mutating_refusal):
            results, hard = pc.verify_writes(
                [("test", fixture, {"container": "flac", "codec": "flac"})],
                out_dir,
                patch=pc.DEFAULT_WRITE_PATCH,
                portable=False,
                decode_audio=False,
                use_docker=False,
                taglib_originals={},
                workers=1,
                keep_copies=False,
            )
        self.assertEqual(len(hard), 1)
        self.assertEqual(results[0]["outcome"], "hard_failure")
        self.assertIn("mutated", results[0]["failure_reason"])

    def test_unexpected_writer_condition_is_hard_failure(self):
        fixture = pc.REPO / "t/fixtures/flac-16-44.flac"
        out_dir = self.root / "out"
        out_dir.mkdir()

        def crash_update(jobs, out, *, log_name, portable=False):
            return [{"path": str(jobs[0][0]), "ok": False, "error_type": "type-error", "error": "boom"}]

        with patch.object(pc, "run_lisp_update_batch", side_effect=crash_update):
            results, hard = pc.verify_writes(
                [("test", fixture, {"container": "flac", "codec": "flac"})],
                out_dir,
                patch=pc.DEFAULT_WRITE_PATCH,
                portable=False,
                decode_audio=False,
                use_docker=False,
                taglib_originals={},
                workers=1,
                keep_copies=False,
            )
        self.assertEqual(len(hard), 1)
        self.assertEqual(results[0]["outcome"], "hard_failure")
        self.assertIn("unexpected writer error", results[0]["failure_reason"])

    def test_end_to_end_local_dir_without_network(self):
        corpus = self.root / "mini-corpus"
        corpus.mkdir()
        for name in ("flac-cover.flac", "opus.opus", "mp3-vbr-id3v24.mp3",
                     "matroska-opus.mka", "webm-opus.webm", "caf-pcm.caf",
                     "adts.aac", "trueaudio.tta"):
            shutil.copyfile(pc.REPO / "t/fixtures" / name, corpus / name)
        (corpus / "garbage.mp3").write_bytes(b"not an audio file at all")
        out_dir = self.root / "run-out"

        rc = pc.main([
            "--dir", str(corpus),
            "--out", str(out_dir),
            "--check-pictures",
            "--no-docker",
            "--no-ffprobe",
            "--no-decode",
        ])
        self.assertEqual(rc, 0)
        report = json.loads((out_dir / "report.json").read_text())
        self.assertEqual(report["read_hard_failures"], [])
        self.assertEqual(report["write_hard_failures"], [])
        self.assertEqual(report["write_summary"]["written"], 8)
        self.assertEqual(report["write_summary"]["hard_failures"], 0)
        # 7 containers accept PNG cover; WebM safely refuses non-empty artwork
        self.assertEqual(report["write_summary"]["picture_write"]["written"], 7)
        self.assertEqual(report["write_summary"]["picture_write"]["refused"], 1)


if __name__ == "__main__":
    unittest.main()
