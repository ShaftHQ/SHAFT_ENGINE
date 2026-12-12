"""Fast-path <150ms hook launcher, <30ms/<35ms guard latency, Windows 9009 stub, and 16 Java anti-pattern tests."""

from __future__ import annotations

import contextlib
import io
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import time
import unittest
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
if str(ROOT) not in sys.path:
    sys.path.insert(0, str(ROOT))

from scripts.agents import guard


class AgentHooksFastpathTest(unittest.TestCase):
    _created_overlay_stub = False

    @classmethod
    def setUpClass(cls) -> None:
        hooks_dir = ROOT / '.chaos-engine' / 'hooks'
        if not (hooks_dir / 'lifecycle.py').is_file():
            hooks_dir.mkdir(parents=True, exist_ok=True)
            for stub_name in ('lifecycle.py', 'kernel.py'):
                stub_file = hooks_dir / stub_name
                if not stub_file.exists():
                    stub_file.write_text('# offline fast-path test stub\n', encoding='utf-8')
            cls._created_overlay_stub = True

    @classmethod
    def tearDownClass(cls) -> None:
        if cls._created_overlay_stub:
            import shutil as _shutil
            _shutil.rmtree(ROOT / '.chaos-engine', ignore_errors=True)

    def _time_guard_invocation(self, payload: dict, *, runs: int = 5) -> tuple[float, subprocess.CompletedProcess[str]]:
        raw = json.dumps(payload)
        env = {**os.environ, "PYTHONPATH": str(ROOT)}
        subprocess.run(
            [sys.executable, "-S", "-m", "scripts.agents.guard"],
            input=raw,
            cwd=ROOT,
            env=env,
            text=True,
            capture_output=True,
            check=True,
        )
        samples_ms: list[float] = []
        last: subprocess.CompletedProcess[str] | None = None
        for _ in range(runs):
            t0 = time.perf_counter()
            last = subprocess.run(
                [sys.executable, "-S", "-m", "scripts.agents.guard"],
                input=raw,
                cwd=ROOT,
                env=env,
                text=True,
                capture_output=True,
                check=True,
            )
            samples_ms.append((time.perf_counter() - t0) * 1000.0)
        assert last is not None
        return min(samples_ms), last

    def _time_fastpath_in_process(self, payload: dict, *, runs: int = 5) -> float:
        raw = json.dumps(payload)
        buf = io.StringIO()
        with contextlib.redirect_stdout(buf):
            guard._try_fast_hook_dispatch(raw)
        samples_ms: list[float] = []
        for _ in range(runs):
            buf = io.StringIO()
            t0 = time.perf_counter()
            with contextlib.redirect_stdout(buf):
                rc = guard._try_fast_hook_dispatch(raw)
            samples_ms.append((time.perf_counter() - t0) * 1000.0)
            self.assertEqual(0, rc)
        return min(samples_ms)

    def test_pretooluse_fastpath_latency_under_30ms_and_wrapper_enforcement(self):
        allow_payload = {
            "hook_event_name": "PreToolUse",
            "tool_name": "Read",
            "cwd": str(ROOT),
            "tool_input": {"file_path": ".grok/config.toml"},
        }
        best_ms, res = self._time_guard_invocation(allow_payload)
        self.assertEqual("", res.stdout.strip())
        self.assertLess(best_ms, 150.0, f"Expected PreToolUse subprocess <150ms, got {best_ms:.2f}ms")
        self.assertLess(self._time_fastpath_in_process(allow_payload), 30.0)

        block_payload = {
            "hook_event_name": "PreToolUse",
            "tool_name": "Bash",
            "cwd": str(ROOT),
            "tool_input": {"command": "./mvnw -pl shaft-mcp test -DheadlessExecution=true"},
        }
        block_ms, block_res = self._time_guard_invocation(block_payload)
        parsed = json.loads(block_res.stdout)
        self.assertEqual("deny", parsed["hookSpecificOutput"]["permissionDecision"])
        self.assertIn("automaticallyOpen=false", parsed["hookSpecificOutput"]["permissionDecisionReason"])
        self.assertLess(block_ms, 150.0, f"Expected PreToolUse block subprocess <150ms, got {block_ms:.2f}ms")
        self.assertLess(self._time_fastpath_in_process(block_payload), 30.0)

        for bad_cmd in (
            "./mvnw test",
            "mvnw.cmd -pl shaft-mcp test -DheadlessExecution=true",
            "./gradlew test",
            "gradlew.bat test -DheadlessExecution=true",
        ):
            self.assertIsNotNone(guard.evaluate_command(bad_cmd), bad_cmd)

        for good_cmd in (
            "./mvnw -pl shaft-mcp test -DheadlessExecution=true -Dallure.automaticallyOpen=false",
            "mvnw.cmd -pl shaft-mcp test -Dtest=FooTest -DheadlessExecution=true -Dallure.automaticallyOpen=false",
            "./gradlew test -DheadlessExecution=true -Dallure.automaticallyOpen=false",
            "gradlew.bat check -DheadlessExecution=true -Dallure.automaticallyOpen=false",
        ):
            self.assertIsNone(guard.evaluate_command(good_cmd), good_cmd)

    def test_remediation_messages_prescribe_path_scoped_git_add(self):
        r8_reason = guard.check_r8_git_stash("git stash")
        self.assertIsNotNone(r8_reason)
        self.assertIn("git add -- <paths>", r8_reason)
        self.assertNotIn("git add -A", r8_reason)

        with mock.patch("scripts.agents.guard._uncommitted_file_count", return_value=2):
            r14_reason = guard.check_r14_hard_reset("git reset --hard HEAD", "Bash", str(ROOT))
        self.assertIsNotNone(r14_reason)
        self.assertIn("git add -- <paths>", r14_reason)
        self.assertNotIn("git add -A", r14_reason)

    def test_posttooluse_java_16_antipatterns_and_under_35ms_latency(self):
        cases = (
            ("LoginTest.java", "class LoginTest { void t() throws Exception { Thread.sleep(1000); } }", "THREAD_SLEEP"),
            ("LoginPage.java", "class LoginPage { Object x = Locator.hasTagName(\"div\").xpath(\"//div\"); }", "SHAFT_LOCATOR_XPATH"),
            ("LoginPage.java", "class LoginPage { Object x = By.xpath(\"/html/body/div[1]\"); }", "ABSOLUTE_XPATH"),
            ("LoginPage.java", "class LoginPage { Object x = Locator.clickableField(\"Submit\"); }", "SMART_LOCATOR_CLICKABLE"),
            ("LoginPage.java", "class LoginPage { Object x = Locator.inputField(\"Email\"); }", "SMART_LOCATOR_INPUT"),
            ("LoginPage.java", "class LoginPage { Object x = SHAFT.GUI.Locator.hasTagName(\"input\").byAxis(); }", "NON_ARIA_SHAFT_LOCATOR"),
            ("LoginPage.java", "class LoginPage { @FindBy(id = \"u\") Object user; }", "PAGE_FACTORY_FINDBY"),
            ("LoginPage.java", "class LoginPage { LoginPage(Object d) { PageFactory.initElements(d, this); } }", "PAGE_FACTORY_INIT"),
            ("LoginTest.java", "class LoginTest { void t() { driver.getDriver().manage().timeouts().implicitlyWait(Duration.ofSeconds(5)); } }", "IMPLICIT_WAIT"),
            ("LoginTest.java", "class LoginTest { void t() { var w = new WebDriverWait(d, Duration.ofSeconds(5)); } }", "EXPLICIT_WEBDRIVER_WAIT"),
            ("LoginPage.java", "class LoginPage { void t() { driver.findElement(By.id(\"a\")); } }", "RAW_FIND_ELEMENT"),
            ("LoginTest.java", "class LoginTest { void t() { driver.element().click(By.id(\"submit\")); } }", "RAW_BY_IN_TEST"),
            ("LoginTest.java", "class LoginTest { void t() { options.setHeadless(false); } }", "HEADED_BROWSER_OVERRIDE"),
            ("LoginTest.java", "class LoginTest { String u = System.getProperty(\"baseUrl\"); }", "DIRECT_SYSTEM_GET_PROPERTY"),
            ("LoginTest.java", "class LoginTest { String password = \"SuperSecret987!\"; }", "HARDCODED_SECRET"),
            ("LoginTest.java", "class LoginTest { void t() { driver.assertThat().browser().url(); Validations.assertThat(); } }", "INCOMPLETE_ASSERTION"),
        )
        with tempfile.TemporaryDirectory() as tmp:
            for filename, code, expected_tag in cases:
                target = Path(tmp) / filename
                target.write_text(code, encoding="utf-8")
                event = {
                    "hook_event_name": "PostToolUse",
                    "tool_name": "Write",
                    "cwd": tmp,
                    "tool_input": {"file_path": str(target)},
                }
                reason = guard.check_posttooluse_java_antipatterns(event)
                self.assertIsNotNone(reason, f"Expected {expected_tag} to block")
                self.assertIn(expected_tag, reason)

            clean_page = Path(tmp) / "CleanPage.java"
            clean_page.write_text(
                "class CleanPage { private final By submit = By.cssSelector(\"[data-testid='ok']\"); }",
                encoding="utf-8",
            )
            clean_test = Path(tmp) / "CleanTest.java"
            clean_test.write_text(
                "class CleanTest { void t() { driver.assertThat().browser().title().isEqualTo(\"Home\").perform(); } }",
                encoding="utf-8",
            )
            self.assertIsNone(
                guard.check_posttooluse_java_antipatterns(
                    {"hook_event_name": "PostToolUse", "tool_name": "Write", "cwd": tmp, "tool_input": {"file_path": str(clean_page)}}
                )
            )
            self.assertIsNone(
                guard.check_posttooluse_java_antipatterns(
                    {"hook_event_name": "PostToolUse", "tool_name": "Edit", "cwd": tmp, "tool_input": {"file_path": str(clean_test)}}
                )
            )

            # Regression: SHAFT engine/CLI/MCP sources under src/main/java/com/shaft/ must NEVER be false-positive blocked
            for fw_rel in (
                "shaft-cli/src/main/java/com/shaft/commandline/command/TestCommand.java",
                "shaft-mcp/src/main/java/com/shaft/mcp/TestAutomationService.java",
            ):
                fw_file = Path(tmp) / fw_rel
                fw_file.parent.mkdir(parents=True, exist_ok=True)
                fw_file.write_text(
                    'package com.shaft; class Demo { String s = System.getProperty("os.name"); void w() throws Exception { Thread.sleep(10); } }',
                    encoding="utf-8",
                )
                self.assertEqual((False, False), guard._classify_shaft_java_target(fw_rel))
                self.assertIsNone(
                    guard.check_posttooluse_java_antipatterns(
                        {"hook_event_name": "PostToolUse", "tool_name": "Edit", "cwd": tmp, "tool_input": {"file_path": str(fw_file)}}
                    ),
                    fw_rel,
                )

            # Adopter PageObject under src/main/java/com/acme/ MUST still be guarded
            adopter_page = Path(tmp) / "src/main/java/com/acme/pages/CheckoutPageObject.java"
            adopter_page.parent.mkdir(parents=True, exist_ok=True)
            adopter_page.write_text(
                'class CheckoutPageObject { Object x = By.xpath("/html/body/div[1]"); }',
                encoding="utf-8",
            )
            adopter_reason = guard.check_posttooluse_java_antipatterns(
                {"hook_event_name": "PostToolUse", "tool_name": "Write", "cwd": tmp, "tool_input": {"file_path": str(adopter_page)}}
            )
            self.assertIsNotNone(adopter_reason)
            self.assertIn("ABSOLUTE_XPATH", adopter_reason)

            bad_test = Path(tmp) / "SlowTest.java"
            bad_test.write_text("class SlowTest { void t() throws Exception { Thread.sleep(250); } }", encoding="utf-8")
            post_payload = {
                "hook_event_name": "PostToolUse",
                "tool_name": "Write",
                "cwd": tmp,
                "tool_input": {"file_path": str(bad_test)},
            }
            best_ms, proc = self._time_guard_invocation(post_payload)
            out = json.loads(proc.stdout)
            self.assertEqual("block", out["decision"])
            self.assertIn("THREAD_SLEEP", out["reason"])
            self.assertLess(best_ms, 150.0, f"Expected PostToolUse guardrail subprocess <150ms, got {best_ms:.2f}ms")
            self.assertLess(self._time_fastpath_in_process(post_payload), 35.0)

    def test_run_guard_launchers_under_150ms_and_skip_windowsapps_9009_stubs(self):
        sh_launcher = ROOT / "tools" / "agent-hooks" / "run-guard.sh"
        cmd_launcher = ROOT / "tools" / "agent-hooks" / "run-guard.cmd"
        ps1_installer = ROOT / "scripts" / "mcp" / "install-shaft-agentic-tools.ps1"
        pre_commit = ROOT / "shaft-engine" / "src" / "main" / "resources" / "examples" / "tools" / "git-hooks" / "pre-commit"

        self.assertTrue(sh_launcher.is_file())
        self.assertTrue(cmd_launcher.is_file())
        for path in (sh_launcher, cmd_launcher, ps1_installer, pre_commit):
            content = path.read_text(encoding="utf-8")
            self.assertIn("WindowsApps", content, str(path))
            self.assertIn("py", content, str(path))

        with tempfile.TemporaryDirectory() as tmp:
            fake_win_apps = Path(tmp) / "Microsoft" / "WindowsApps"
            fake_win_apps.mkdir(parents=True)
            stub_py3 = fake_win_apps / "python3"
            stub_py3.write_bytes(b"")
            os.chmod(stub_py3, 0o755)

            stub_9009_dir = Path(tmp) / "stub9009"
            stub_9009_dir.mkdir()
            stub_9009 = stub_9009_dir / "python3"
            stub_9009.write_text("#!/bin/sh\nexit 9009\n", encoding="utf-8")
            os.chmod(stub_9009, 0o755)

            real_bin = Path(sys.executable).parent
            composed_path = os.pathsep.join([str(fake_win_apps), str(stub_9009_dir), str(real_bin), "/usr/bin", "/bin"])
            env = {**os.environ, "PATH": composed_path}
            env.pop("SHAFT_HOOK_PYTHON", None)
            payload = json.dumps(
                {
                    "hook_event_name": "PreToolUse",
                    "tool_name": "Bash",
                    "cwd": str(ROOT),
                    "tool_input": {"command": "mvn test"},
                }
            )
            samples_ms: list[float] = []
            res = None
            for _ in range(3):
                t0 = time.perf_counter()
                res = subprocess.run(
                    ["/bin/sh", str(sh_launcher)],
                    input=payload,
                    cwd=ROOT,
                    env=env,
                    text=True,
                    capture_output=True,
                    check=True,
                )
                samples_ms.append((time.perf_counter() - t0) * 1000.0)
            assert res is not None
            parsed = json.loads(res.stdout)
            self.assertEqual("deny", parsed["hookSpecificOutput"]["permissionDecision"])
            self.assertLess(min(samples_ms), 150.0, f"Expected run-guard.sh <150ms, got {min(samples_ms):.2f}ms")


if __name__ == "__main__":
    unittest.main()
