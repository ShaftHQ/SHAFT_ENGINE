"""Tests for fail-closed user-guide dispatch verification (#8199)."""

from __future__ import annotations

import base64
from datetime import datetime, timezone
import json
import subprocess  # nosec B404 - mock CompletedProcess objects only.
import sys
import unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parents[2]))  # noqa: E402 - self-locating under python3 -I

from scripts.ci import verify_user_guide_dispatch as mod  # noqa: E402

ROOT = Path(__file__).resolve().parents[2]


def _ok(payload: dict[str, object]) -> subprocess.CompletedProcess[str]:
    return subprocess.CompletedProcess(["gh"], 0, stdout=json.dumps(payload), stderr="")


class VerifyUserGuideDispatchTest(unittest.TestCase):
    def test_fails_when_target_workflow_lacks_listener(self) -> None:
        yaml_b64 = base64.b64encode(b"on:\n  workflow_dispatch:\n").decode()

        def caller(args: list[str], input_text: str | None = None) -> subprocess.CompletedProcess[str]:
            if "actions/workflows" in args[0]:
                return _ok({"workflows": [{"path": ".github/workflows/deploy.yml", "state": "active"}]})
            return _ok({"content": yaml_b64})

        with self.assertRaisesRegex(RuntimeError, "No active workflow"):
            mod.dispatch_and_verify(
                "ShaftHQ/shafthq.github.io",
                "shaft-engine-release",
                {"version": "10.5.0"},
                api_caller=caller,
            )

    def test_fails_when_dispatch_starts_zero_runs(self) -> None:
        yaml_b64 = base64.b64encode(
            b"on:\n  repository_dispatch:\n    types: [shaft-engine-release]\n"
        ).decode()

        def caller(args: list[str], input_text: str | None = None) -> subprocess.CompletedProcess[str]:
            path = args[-1] if "--method" not in args else args[2]
            if "actions/workflows" in path:
                return _ok({"workflows": [{"path": ".github/workflows/deploy.yml", "state": "active"}]})
            if "contents/.github/workflows" in path:
                return _ok({"content": yaml_b64})
            if "dispatches" in path:
                return subprocess.CompletedProcess(["gh"], 0, stdout="", stderr="")
            return _ok({"workflow_runs": []})

        with self.assertRaisesRegex(RuntimeError, "no workflow run started"):
            mod.dispatch_and_verify(
                "ShaftHQ/shafthq.github.io",
                "shaft-engine-release",
                {"version": "10.5.0"},
                timeout_seconds=1,
                poll_interval_seconds=1,
                api_caller=caller,
                sleeper=lambda _s: None,
                now_fn=lambda: datetime(2026, 12, 8, 21, 0, 0, tzinfo=timezone.utc),
            )

    def test_succeeds_when_listener_and_post_dispatch_run_exist(self) -> None:
        yaml_b64 = base64.b64encode(
            b"on:\n  repository_dispatch:\n    types: [shaft-engine-release]\n"
        ).decode()

        def caller(args: list[str], input_text: str | None = None) -> subprocess.CompletedProcess[str]:
            path = args[-1] if "--method" not in args else args[2]
            if "actions/workflows" in path:
                return _ok({"workflows": [{"path": ".github/workflows/deploy.yml", "state": "active"}]})
            if "contents/.github/workflows" in path:
                return _ok({"content": yaml_b64})
            if "dispatches" in path:
                return subprocess.CompletedProcess(["gh"], 0, stdout="", stderr="")
            return _ok({"workflow_runs": [{"id": 987654321}]})

        run_id = mod.dispatch_and_verify(
            "ShaftHQ/shafthq.github.io",
            "shaft-engine-release",
            {"version": "10.5.0"},
            api_caller=caller,
            sleeper=lambda _s: None,
        )
        self.assertEqual(987654321, run_id)

    def test_release_workflow_enforces_dispatch_verification(self) -> None:
        workflow = (ROOT / ".github/workflows/mavenCentral_cd.yml").read_text(encoding="utf-8")
        self.assertIn("scripts/ci/verify_user_guide_dispatch.py", workflow)
        self.assertNotIn("peter-evans/repository-dispatch", workflow)


if __name__ == "__main__":
    unittest.main()
