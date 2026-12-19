"""Unit tests for scripts/ci/review_scratch.py (L78 review-scratch gate)."""

from __future__ import annotations

import importlib.util
import io
import json
import os
import subprocess
import sys
import tarfile
import tempfile
import unittest
import unittest.mock
from contextlib import redirect_stdout
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SPEC = importlib.util.spec_from_file_location("review_scratch", ROOT / "scripts/ci/review_scratch.py")
if SPEC is None or SPEC.loader is None:
    raise RuntimeError("cannot load scripts/ci/review_scratch.py")
review_scratch = importlib.util.module_from_spec(SPEC)
sys.modules[SPEC.name] = review_scratch
SPEC.loader.exec_module(review_scratch)


def _run_git(cwd: Path, *args: str) -> str:
    result = subprocess.run(
        ["git", "-C", str(cwd), *args],
        capture_output=True,
        text=True,
        encoding="utf-8",
        check=True,
        timeout=30,
    )
    return result.stdout.strip()


def _init_repo_with_origin(base: Path) -> tuple[Path, Path, str, str]:
    origin = base / "origin.git"
    repo = base / "repo"
    origin.mkdir()
    repo.mkdir()
    _run_git(origin, "init", "--bare", "-b", "main")
    _run_git(repo, "init", "-b", "main")
    _run_git(repo, "config", "user.name", "Test User")
    _run_git(repo, "config", "user.email", "test@example.invalid")
    (repo / "README.md").write_text("hello\n", encoding="utf-8")
    _run_git(repo, "add", "README.md")
    _run_git(repo, "commit", "-m", "init")
    pushed_sha = _run_git(repo, "rev-parse", "HEAD")
    _run_git(repo, "remote", "add", "origin", str(origin))
    _run_git(repo, "push", "-u", "origin", "main")
    (repo / "local.txt").write_text("unpushed\n", encoding="utf-8")
    _run_git(repo, "add", "local.txt")
    _run_git(repo, "commit", "-m", "local only")
    unpushed_sha = _run_git(repo, "rev-parse", "HEAD")
    return repo, origin, pushed_sha, unpushed_sha


class ReviewScratchTest(unittest.TestCase):
    def test_under_rejects_sibling_prefix_and_accepts_descendants(self) -> None:
        with tempfile.TemporaryDirectory() as raw:
            root = Path(raw) / "foo"
            child = root / "bar"
            sibling = Path(raw) / "foo2"
            child.mkdir(parents=True)
            sibling.mkdir(parents=True)
            self.assertTrue(review_scratch._under(root, root))
            self.assertTrue(review_scratch._under(child, root))
            self.assertFalse(review_scratch._under(sibling, root))

    def test_workspace_root_prefers_cursor_then_chaos_engine(self) -> None:
        with tempfile.TemporaryDirectory() as raw:
            cursor_ws = (Path(raw) / "cursor").resolve()
            ce_ws = (Path(raw) / "ce").resolve()
            with unittest.mock.patch.dict(os.environ, {"CURSOR_WORKSPACE": str(cursor_ws), "CHAOS_ENGINE_WORKSPACE": str(ce_ws)}):
                self.assertEqual(review_scratch.workspace_root(), cursor_ws)
            with unittest.mock.patch.dict(os.environ, {"CURSOR_WORKSPACE": "", "CHAOS_ENGINE_WORKSPACE": str(ce_ws)}):
                self.assertEqual(review_scratch.workspace_root(), ce_ws)

    def test_sha_on_origin_accepts_pushed_and_rejects_unpushed_or_short(self) -> None:
        with tempfile.TemporaryDirectory() as raw:
            repo, _origin, pushed, unpushed = _init_repo_with_origin(Path(raw))
            self.assertFalse(review_scratch.sha_on_origin(repo, pushed[:6]))
            self.assertFalse(review_scratch.sha_on_origin(repo, "deadbeef"))
            self.assertFalse(review_scratch.sha_on_origin(repo, unpushed))
            self.assertTrue(review_scratch.sha_on_origin(repo, pushed[:12]))
            self.assertTrue(review_scratch.sha_on_origin(repo, pushed))

    def test_archive_scratch_round_trip_and_rejections(self) -> None:
        with tempfile.TemporaryDirectory() as raw:
            base = Path(raw)
            repo, _origin, pushed, unpushed = _init_repo_with_origin(base)
            with self.assertRaises(ValueError):
                review_scratch.create_archive_scratch(repo, unpushed)

            target = base / "archive-out"
            with unittest.mock.patch.object(review_scratch, "canonical_temp_root", return_value=base.resolve()), \
                    unittest.mock.patch.dict(os.environ, {"CHAOS_ENGINE_WORKSPACE": str(base / "other-ws"), "CURSOR_WORKSPACE": ""}):
                created = review_scratch.create_archive_scratch(repo, pushed, dest=target)
                self.assertEqual(created, target)
                receipt = json.loads((created / ".ce-review-scratch.json").read_text(encoding="utf-8"))
                self.assertEqual(receipt["kind"], "archive")
                self.assertEqual(receipt["sha"], pushed)
                self.assertTrue((created / "README.md").is_file())
                result = review_scratch.evaluate(receipt)
                self.assertTrue(result["ok"], result)

                buf = io.StringIO()
                with redirect_stdout(buf):
                    rc = review_scratch.main(["check", str(created / ".ce-review-scratch.json")])
                self.assertEqual(rc, 0)
                self.assertTrue(json.loads(buf.getvalue())["ok"])

                with unittest.mock.patch.dict(os.environ, {"CHAOS_ENGINE_WORKSPACE": str(base.resolve())}):
                    under_ws = review_scratch.evaluate(receipt)
                    self.assertFalse(under_ws["ok"])
                    self.assertEqual(under_ws["hits"], ["archive-temp-root-under-workspace"])

                outside_dir = base / "outside"
                outside_dir.mkdir()
                with unittest.mock.patch.object(review_scratch, "canonical_temp_root", return_value=(base / "tmp-root").resolve()):
                    not_tmp = review_scratch.evaluate({**receipt, "path": str(outside_dir)})
                    self.assertFalse(not_tmp["ok"])
                    self.assertEqual(not_tmp["hits"], ["archive-scratch-not-under-tmp"])

                (created / "__pycache__").mkdir()
                dirty = review_scratch.evaluate(receipt)
                self.assertFalse(dirty["ok"])
                self.assertEqual(dirty["hits"], ["scratch-has-pycache-dirt"])

    def test_archive_scratch_rejects_escaping_symlink_with_data_filter(self) -> None:
        with tempfile.TemporaryDirectory() as raw:
            base = Path(raw)
            repo, _origin, pushed, _unpushed = _init_repo_with_origin(base)
            self.assertTrue(review_scratch.sha_on_origin(repo, pushed))
            buf = io.BytesIO()
            with tarfile.open(fileobj=buf, mode="w") as tar:
                entry = tarfile.TarInfo(name="escape-link")
                entry.type = tarfile.SYMTYPE
                entry.linkname = "/etc/passwd"
                tar.addfile(entry)
            tar_bytes = buf.getvalue()
            real_run = subprocess.run

            def fake_run(cmd, *args, **kwargs):
                if "archive" in cmd:
                    return subprocess.CompletedProcess(cmd, 0, stdout=tar_bytes, stderr=b"")
                return real_run(cmd, *args, **kwargs)

            with unittest.mock.patch.object(review_scratch.subprocess, "run", side_effect=fake_run):
                with self.assertRaises(tarfile.FilterError):
                    review_scratch.create_archive_scratch(repo, pushed, dest=base / "archive-bad")
                with unittest.mock.patch.object(review_scratch.tarfile, "data_filter", None):
                    delattr(review_scratch.tarfile, "data_filter")
                    with self.assertRaises(RuntimeError):
                        review_scratch.create_archive_scratch(repo, pushed, dest=base / "archive-nodf")
            self.assertEqual(False, os.path.lexists(base / "archive-bad"))
            self.assertEqual(False, os.path.lexists(base / "archive-nodf"))

    def test_git_and_archive_pass_core_longpaths_and_reject_existing_or_symlink_dest(self) -> None:
        with tempfile.TemporaryDirectory() as raw:
            base = Path(raw)
            repo, _origin, pushed, _unpushed = _init_repo_with_origin(base)
            seen_cmds: list[list[str]] = []
            real_run = subprocess.run

            def spy_run(cmd, *args, **kwargs):
                seen_cmds.append(list(cmd))
                return real_run(cmd, *args, **kwargs)

            dest = base / "archive-ok"
            with unittest.mock.patch.object(review_scratch.subprocess, "run", side_effect=spy_run):
                review_scratch.create_archive_scratch(repo, pushed, dest=dest)
            self.assertTrue(any(cmd[:3] == ["git", "-c", "core.longpaths=true"] and "archive" in cmd for cmd in seen_cmds))
            self.assertTrue(any(cmd[:3] == ["git", "-c", "core.longpaths=true"] and "rev-parse" in cmd for cmd in seen_cmds))

            # Pre-existing directory, file, live symlink, and dangling symlink must be rejected.
            with self.assertRaises(ValueError):
                review_scratch.create_archive_scratch(repo, pushed, dest=dest)

            existing_file = base / "existing.txt"
            existing_file.write_text("keep\n", encoding="utf-8")
            with self.assertRaises(ValueError):
                review_scratch.create_archive_scratch(repo, pushed, dest=existing_file)
            self.assertEqual(existing_file.read_text(encoding="utf-8"), "keep\n")

            live_link = base / "live-link"
            live_link.symlink_to(dest)
            with self.assertRaises(ValueError):
                review_scratch.create_archive_scratch(repo, pushed, dest=live_link)

            dangling_link = base / "dangling-link"
            dangling_link.symlink_to(base / "does-not-exist")
            with self.assertRaises(ValueError):
                review_scratch.create_archive_scratch(repo, pushed, dest=dangling_link)
            with self.assertRaises(ValueError):
                review_scratch.create_detached_scratch(repo, pushed, dangling_link)

    def test_detached_scratch_verifies_head_matches_sha_and_is_detached(self) -> None:
        with tempfile.TemporaryDirectory() as raw:
            base = Path(raw)
            repo, _origin, pushed, _unpushed = _init_repo_with_origin(base)
            # Create and push a second commit so both commits are on origin/*.
            (repo / "second.txt").write_text("two\n", encoding="utf-8")
            _run_git(repo, "add", "second.txt")
            _run_git(repo, "commit", "-m", "second")
            second_pushed = _run_git(repo, "rev-parse", "HEAD")
            _run_git(repo, "push", "origin", "main")

            dest = base / "detached-head-check"
            review_scratch.create_detached_scratch(repo, pushed, dest)
            receipt = json.loads((dest / ".ce-review-scratch.json").read_text(encoding="utf-8"))
            self.assertTrue(review_scratch.evaluate(receipt)["ok"])
            self.assertTrue(review_scratch.evaluate({**receipt, "sha": pushed[:12]})["ok"])

            # Mismatched HEAD vs receipt sha fails closed.
            mismatch = review_scratch.evaluate({**receipt, "sha": second_pushed})
            self.assertFalse(mismatch["ok"])
            self.assertIn("detached-scratch-head-mismatch", mismatch["hits"])

            # Short sha fallback without repo works for prefix and rejects mismatch.
            self.assertEqual(review_scratch._verify_detached_head(dest, pushed[:12]), [])
            self.assertEqual(
                review_scratch._verify_detached_head(dest, second_pushed[:12]),
                ["detached-scratch-head-mismatch"],
            )

            # Repo rev-parse failure fails closed.
            real_run = subprocess.run

            def fail_repo_rev_parse(cmd, *args, **kwargs):
                if str(repo) in cmd and "rev-parse" in cmd:
                    return subprocess.CompletedProcess(cmd, 128, stdout="", stderr="fatal")
                return real_run(cmd, *args, **kwargs)

            with unittest.mock.patch.object(review_scratch.subprocess, "run", side_effect=fail_repo_rev_parse):
                self.assertEqual(
                    review_scratch._verify_detached_head(dest, pushed[:12], repo=repo),
                    ["detached-scratch-head-mismatch"],
                )

            # Timeout or OSError while checking HEAD fails closed.
            with unittest.mock.patch.object(
                review_scratch.subprocess, "run", side_effect=subprocess.TimeoutExpired(["git"], 30)
            ):
                self.assertEqual(
                    review_scratch._verify_detached_head(dest, pushed, repo=repo),
                    ["detached-scratch-head-failed"],
                )
            with unittest.mock.patch.object(review_scratch.subprocess, "run", side_effect=OSError("boom")):
                self.assertEqual(
                    review_scratch._verify_detached_head(dest, pushed, repo=repo),
                    ["detached-scratch-head-failed"],
                )

            # Attached branch pointing at the same commit must be rejected as not detached.
            _run_git(dest, "checkout", "-b", "attached-branch")
            attached = review_scratch.evaluate(receipt)
            self.assertFalse(attached["ok"])
            self.assertIn("detached-scratch-not-detached", attached["hits"])

    def test_detached_scratch_round_trip_and_fail_closed_rejections(self) -> None:
        with tempfile.TemporaryDirectory() as raw:
            base = Path(raw)
            repo, _origin, pushed, unpushed = _init_repo_with_origin(base)
            dest = base / "detached"
            with self.assertRaises(ValueError):
                review_scratch.create_detached_scratch(repo, unpushed, dest)
            self.assertFalse(dest.exists())

            created = review_scratch.create_detached_scratch(repo, pushed, dest)
            self.assertEqual(created, dest)
            with self.assertRaises(ValueError):
                review_scratch.create_detached_scratch(repo, pushed, dest)
            receipt = json.loads((dest / ".ce-review-scratch.json").read_text(encoding="utf-8"))
            self.assertTrue(review_scratch.evaluate(receipt)["ok"])

            # Trailing-space filename and U+2028 framing must NOT match receipt carve-out.
            with unittest.mock.patch.object(
                review_scratch.subprocess,
                "run",
                return_value=subprocess.CompletedProcess(["git"], 0, stdout="?? .ce-review-scratch.json \0", stderr=""),
            ):
                trailing = review_scratch._hits_detached_path(dest)
            self.assertEqual(trailing, ["detached-scratch-dirty-porcelain"])

            with unittest.mock.patch.object(
                review_scratch.subprocess,
                "run",
                return_value=subprocess.CompletedProcess(
                    ["git"], 0, stdout="?? .ce-review-scratch.json\0?? .ce-review-scratch.json\u2028\0", stderr=""
                ),
            ):
                sep_bypass = review_scratch._hits_detached_path(dest)
            self.assertEqual(sep_bypass, ["detached-scratch-dirty-porcelain"])

            # Non-zero git status, TimeoutExpired, and OSError must fail closed.
            with unittest.mock.patch.object(
                review_scratch.subprocess,
                "run",
                return_value=subprocess.CompletedProcess(["git"], 128, stdout="", stderr="fatal"),
            ):
                status_fail = review_scratch._hits_detached_path(dest)
            self.assertEqual(status_fail, ["detached-scratch-status-failed"])

            with unittest.mock.patch.object(
                review_scratch.subprocess,
                "run",
                side_effect=subprocess.TimeoutExpired(["git"], 30),
            ):
                timeout_fail = review_scratch._hits_detached_path(dest)
            self.assertEqual(timeout_fail, ["detached-scratch-status-failed"])

            with unittest.mock.patch.object(review_scratch.subprocess, "run", side_effect=OSError("boom")):
                os_fail = review_scratch._hits_detached_path(dest)
            self.assertEqual(os_fail, ["detached-scratch-status-failed"])

            # Receipt replaced by symlink must fail closed.
            with unittest.mock.patch.object(Path, "is_symlink", return_value=True):
                symlink_receipt = review_scratch._hits_detached_path(dest)
            self.assertEqual(symlink_receipt, ["detached-scratch-dirty-porcelain"])

            # Tracked/modified .ce-review-scratch.json must fail.
            with unittest.mock.patch.object(
                review_scratch.subprocess,
                "run",
                return_value=subprocess.CompletedProcess(["git"], 0, stdout=" M .ce-review-scratch.json\0", stderr=""),
            ):
                modified = review_scratch._hits_detached_path(dest)
            self.assertEqual(modified, ["detached-scratch-dirty-porcelain"])

            # Repo configured with status.showUntrackedFiles=no must still detect stray untracked files.
            _run_git(dest, "config", "status.showUntrackedFiles", "no")
            (dest / "stray.txt").write_text("dirty\n", encoding="utf-8")
            dirty = review_scratch.evaluate(receipt)
            self.assertFalse(dirty["ok"])
            self.assertEqual(dirty["hits"], ["detached-scratch-dirty-porcelain"])

            missing_git = base / "no-git"
            missing_git.mkdir()
            no_git = review_scratch.evaluate({**receipt, "path": str(missing_git)})
            self.assertFalse(no_git["ok"])
            self.assertEqual(no_git["hits"], ["detached-scratch-missing-git"])

    def test_evaluate_rejects_invalid_receipts_and_flags(self) -> None:
        self.assertFalse(review_scratch.evaluate(None)["ok"])
        bad = review_scratch.evaluate({
            "kind": "linked-worktree",
            "unpushed_tip": True,
            "local_only_branch": True,
        })
        self.assertFalse(bad["ok"])
        self.assertEqual(
            bad["hits"],
            [
                "scratch-kind-not-archive-or-detached-pushed",
                "scratch-missing-repo-or-sha",
                "missing-scratch-path",
                "unpushed-tip-forbidden",
            ],
        )

        with tempfile.TemporaryDirectory() as raw:
            receipt_file = Path(raw) / "bad.json"
            receipt_file.write_text(json.dumps({"kind": "archive", "path": str(Path(raw) / "nope")}), encoding="utf-8")
            buf = io.StringIO()
            with redirect_stdout(buf):
                rc = review_scratch.main(["check", str(receipt_file)])
            self.assertEqual(rc, 1)
            self.assertIn("scratch-path-missing", json.loads(buf.getvalue())["hits"])


if __name__ == "__main__":
    unittest.main()
