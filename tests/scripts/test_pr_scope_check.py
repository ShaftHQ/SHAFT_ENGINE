"""Unit tests for scripts/ci/pr_scope_check.py (#8266)."""

from __future__ import annotations

import unittest
from pathlib import Path
import sys as _sys

_sys.path.insert(0, str(Path(__file__).resolve().parents[2]))  # noqa: E402,E702 - self-locating under python3 -I (#7197)
from scripts.ci import pr_scope_check as scope


class PrScopeCheckTest(unittest.TestCase):
    def test_accepts_single_bullet_prefixes_and_comments(self):
        body = "## Scope\n- `scripts/ci/` — CI helpers\n- pom.xml\n"
        res = scope.evaluate(body, ["scripts/ci/pr_scope_check.py", "pom.xml"])
        self.assertTrue(res["ok"], res)
        self.assertEqual(["scripts/ci/", "pom.xml"], res["prefixes"])

    def test_parses_comma_separated_backticked_paths_on_single_bullet(self):
        body = "## Scope\n- `scripts/ci/pr_scope_check.py`, `tests/scripts/test_pr_scope_check.py`\n"
        res = scope.evaluate(
            body,
            ["scripts/ci/pr_scope_check.py", "tests/scripts/test_pr_scope_check.py"],
        )
        self.assertTrue(res["ok"], res)
        self.assertEqual(
            ["scripts/ci/pr_scope_check.py", "tests/scripts/test_pr_scope_check.py"],
            res["prefixes"],
        )

    def test_rejects_brace_expansion_with_actionable_hint(self):
        body = "## Scope\n- `shaft-engine/src/test/java/com/shaft/test/unittests/{FileA,FileB}.java`\n"
        res = scope.evaluate(body, ["shaft-engine/src/test/java/com/shaft/test/unittests/FileA.java"])
        self.assertFalse(res["ok"])
        self.assertIn("unsupported brace expansion", res["error"])
        self.assertIn("{a,b}", res["error"])
        failures = scope.pr_scope_failures(body, ["shaft-engine/src/test/java/com/shaft/test/unittests/FileA.java"])
        self.assertTrue(any("H-PR-SCOPE" in f and "brace expansion" in f for f in failures), failures)

    def test_rejects_malformed_space_or_wildcard_scope_tokens(self):
        body = "## Scope\n- `scripts/ci/*.py`\n"
        res = scope.evaluate(body, ["scripts/ci/pr_scope_check.py"])
        self.assertFalse(res["ok"])
        self.assertIn("unsupported glob wildcard", res["error"])

        space_body = "## Scope\n- `scripts/ci/a.py scripts/ci/b.py`\n"
        res2 = scope.evaluate(space_body, ["scripts/ci/a.py"])
        self.assertFalse(res2["ok"])
        self.assertIn("contains spaces", res2["error"])


if __name__ == "__main__":
    unittest.main()
