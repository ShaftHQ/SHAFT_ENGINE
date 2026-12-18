"""Setup lock SHA-256 pin refresh contract tests (#6357)."""

import hashlib
import io
import tempfile
import unittest
from contextlib import redirect_stdout
from pathlib import Path

import sys as _sys; from pathlib import Path as _Path; _sys.path.insert(0, str(_Path(__file__).resolve().parents[2]))  # noqa: E402,E702 - self-locating under python3 -I (#7197)
from scripts.ci import refresh_setup_lock_pins as pins

OLD = "a" * 64
LOCK = '{\r\n  "name": "fixture"\r\n}\r\n'
CANONICAL = hashlib.sha256(LOCK.replace("\r\n", "\n").encode("utf-8")).hexdigest()


class RefreshSetupLockPinsTest(unittest.TestCase):
    def setUp(self):
        temporary = tempfile.TemporaryDirectory()
        self.addCleanup(temporary.cleanup)
        self.root = Path(temporary.name)
        (self.root / "res").mkdir()
        (self.root / "res/package-lock.json").write_bytes(LOCK.encode("utf-8"))
        self.java = self.root / "Planner.java"
        self.java.write_text(
            "class Planner {\n"
            f'    public static final String BARE_LOCK_SHA256 =\n            "{OLD}";\n'
            f'    static final String PREFIXED_LOCK_SHA256 = "sha256:{OLD}";\n'
            f'    static final String OTHER_SHA256 = "{OLD}";\n'
            "}\n",
            encoding="utf-8",
        )
        self.pins = (
            pins.LockPin("res/package-lock.json", "Planner.java", "BARE_LOCK_SHA256"),
            pins.LockPin("res/package-lock.json", "Planner.java", "PREFIXED_LOCK_SHA256"),
        )

    def test_canonical_digest_normalizes_crlf_and_cr_to_lf(self):
        self.assertEqual(CANONICAL, pins.canonical_digest(self.root / "res/package-lock.json"))

    def test_check_reports_drift_with_fingerprint_and_fails(self):
        output = io.StringIO()
        with redirect_stdout(output):
            code = pins.main(["--root", str(self.root), "--check"], self.pins)
        self.assertEqual(1, code)
        self.assertIn(pins.FINGERPRINT, output.getvalue())
        self.assertIn(OLD, self.java.read_text(encoding="utf-8"))

    def test_write_rewrites_only_pinned_constants_and_keeps_sha256_prefix(self):
        with redirect_stdout(io.StringIO()):
            code = pins.main(["--root", str(self.root), "--write"], self.pins)
        text = self.java.read_text(encoding="utf-8")
        self.assertEqual(0, code)
        self.assertIn(f'BARE_LOCK_SHA256 =\n            "{CANONICAL}";', text)
        self.assertIn(f'PREFIXED_LOCK_SHA256 = "sha256:{CANONICAL}";', text)
        self.assertIn(f'OTHER_SHA256 = "{OLD}";', text)

    def test_check_passes_after_write(self):
        with redirect_stdout(io.StringIO()):
            pins.main(["--root", str(self.root), "--write"], self.pins)
            self.assertEqual(0, pins.main(["--root", str(self.root), "--check"], self.pins))

    def test_missing_constant_is_an_error_not_a_silent_skip(self):
        broken = (pins.LockPin("res/package-lock.json", "Planner.java", "ABSENT_LOCK_SHA256"),)
        with self.assertRaises(pins.PinError):
            pins.refresh(self.root, broken, write=False)

    def test_repository_pins_cover_every_bundled_setup_lockfile(self):
        resources = pins.ROOT / "shaft-infrastructure/src/main/resources"
        bundled = {path.relative_to(pins.ROOT).as_posix() for path in resources.rglob("package-lock.json")}
        self.assertEqual(bundled, {pin.lockfile for pin in pins.PINS})

    def test_repository_pins_match_their_lockfiles(self):
        self.assertEqual([], pins.refresh(pins.ROOT, pins.PINS, write=False))


class SetupNpmAutomationContractTest(unittest.TestCase):
    """#6369 Dependabot npm coverage and #6370 BOT_TOKEN guard."""

    ROOT = Path(__file__).resolve().parents[2]

    def test_dependabot_npm_entry_covers_every_bundled_setup_lockfile(self):
        text = (self.ROOT / ".github/dependabot.yml").read_text(encoding="utf-8")
        self.assertEqual(2, text.count('package-ecosystem: "npm"'))
        blocks = [
            part.split("package-ecosystem:", 1)[0]
            for part in text.split('package-ecosystem: "npm"')[1:]
        ]
        covered = "\n".join(blocks)
        for lock in (self.ROOT / "shaft-infrastructure/src/main/resources/com/shaft/infrastructure").glob(
            "*/package-lock.json"
        ):
            with self.subTest(lock=lock.parent.name):
                self.assertIn(f'- "/{lock.parent.relative_to(self.ROOT).as_posix()}"', covered)
        lighthouse = next(block for block in blocks if "/lighthouse\"" in block)
        other = next(block for block in blocks if "appium-uiautomator2-driver" in block)
        self.assertIn('interval: "weekly"', lighthouse)
        self.assertIn('interval: "weekly"', other)
        self.assertIn("groups:", lighthouse)
        self.assertIn("lighthouse-coupled:", lighthouse)
        self.assertIn("lighthouse-coupled-security:", lighthouse)
        for name in ("glob", "minimatch", "path-scurry", "@isaacs/brace-expansion"):
            self.assertIn(name, lighthouse)
        self.assertNotIn("appium-uiautomator2-driver", lighthouse)
        self.assertIn("group-by: dependency-name", other)
        self.assertNotIn("/lighthouse\"", other)

    def test_maven_build_plugin_group_is_narrow_and_first_match(self):
        text = (self.ROOT / ".github/dependabot.yml").read_text(encoding="utf-8")
        maven = text.split('package-ecosystem: "maven"', 1)[1]
        self.assertLess(maven.index("google-grpc-protobuf:"), maven.index("maven-build-plugins:"))
        self.assertLess(maven.index("maven-build-plugins:"), maven.index("maven-plugins:"))
        self.assertLess(maven.index("maven-plugins:"), maven.index("maven-minor-patch:"))
        self.assertLess(maven.index("maven-minor-patch:"), maven.index("aligned-maven-dependencies:"))
        self.assertLess(maven.index("maven-build-plugins-security:"), maven.index("maven-plugins-security:"))
        self.assertLess(maven.index("maven-plugins-security:"), maven.index("aligned-maven-security:"))
        plugins = maven.split("maven-build-plugins:", 1)[1].split("maven-plugins:", 1)[0]
        security = maven.split("maven-build-plugins-security:", 1)[1].split("maven-plugins-security:", 1)[0]
        for name in (
            "org.apache.maven.plugins:maven-compiler-plugin",
            "org.apache.maven.plugins:maven-enforcer-plugin",
            "org.codehaus.mojo:versions-maven-plugin",
            "org.apache.maven.plugins:maven-jar-plugin",
            "org.apache.maven.plugins:maven-install-plugin",
        ):
            self.assertIn(name, plugins)
            self.assertIn(name, security)
        self.assertIn("com.networknt:json-schema-validator", maven)
        self.assertIn("version-update:semver-major", maven)
        self.assertNotIn("org.apache.maven.surefire:surefire-testng", maven)
        self.assertNotIn('versions: ["3.6.x"]', maven)
        self.assertNotIn("multi-ecosystem-groups", text)

    def test_logback_group_is_not_swallowed_by_the_catch_all(self) -> None:
        """Dependabot uses the first matching group. Catch-alls would otherwise
        split classic and core or fold them away."""
        text = (self.ROOT / ".github/dependabot.yml").read_text(encoding="utf-8")
        maven = text.split('package-ecosystem: "maven"', 1)[1]
        self.assertLess(maven.index("\n      logback:"), maven.index("\n      maven-minor-patch:"))
        self.assertLess(maven.index("\n      maven-minor-patch:"), maven.index("\n      aligned-maven-dependencies:"))
        self.assertLess(maven.index("\n      logback-security:"), maven.index("\n      aligned-maven-security:"))
        version = maven.split("\n      logback:", 1)[1].split("\n      maven-minor-patch:", 1)[0]
        security = maven.split("\n      logback-security:", 1)[1].split("\n      aligned-maven-security:", 1)[0]
        catch_all = maven.split("\n      aligned-maven-dependencies:", 1)[1].split("\n      ", 1)[0]
        security_catch_all = maven.split("\n      aligned-maven-security:", 1)[1]
        for name in ("ch.qos.logback:logback-classic", "ch.qos.logback:logback-core"):
            self.assertIn(name, version)
            self.assertIn(name, security)
            self.assertNotIn(name, catch_all)
            self.assertNotIn(name, security_catch_all)
        self.assertNotIn("group-by:", version)
        self.assertIn("applies-to: security-updates", security)
        self.assertNotIn('- "*"', version)

    def test_dependabot_uses_weekly_grouped_policies_for_all_ecosystems(self) -> None:
        import yaml
        doc = yaml.safe_load((self.ROOT / ".github/dependabot.yml").read_text(encoding="utf-8"))
        updates = doc["updates"]
        self.assertEqual(5, len(updates))
        for entry in updates:
            self.assertEqual("weekly", entry["schedule"]["interval"])
            self.assertGreaterEqual(entry["open-pull-requests-limit"], 5)
            self.assertIn("groups", entry)
        maven = next(entry for entry in updates if entry["package-ecosystem"] == "maven")
        self.assertIn("/shaft-dashboard", maven["directories"])
        self.assertIn("/shaft-dashboard-maven-plugin", maven["directories"])
        for group_name in (
            "google-grpc-protobuf",
            "errorprone",
            "jave",
            "selenium-appium",
            "jackson",
            "maven-build-plugins",
            "maven-plugins",
            "logback",
            "maven-minor-patch",
            "aligned-maven-dependencies",
        ):
            self.assertIn(group_name, maven["groups"])
        actions = next(entry for entry in updates if entry["package-ecosystem"] == "github-actions")
        self.assertIn("github-actions-minor-patch", actions["groups"])
        self.assertEqual(["minor", "patch"], actions["groups"]["github-actions-minor-patch"]["update-types"])

    def test_refresh_job_guards_bot_token_and_names_fallback(self):
        text = (self.ROOT / ".github/workflows/setup-lock-pins-push.yml").read_text(encoding="utf-8")
        self.assertIn("Verify BOT_TOKEN can push", text)
        self.assertIn("BOT_TOKEN expired or lacks push", text)
        self.assertIn("Lock-pin push rejected", text)
        self.assertGreaterEqual(text.count("refresh_setup_lock_pins.py --write' on the PR branch"), 2)
        self.assertLess(text.index("Verify BOT_TOKEN can push"), text.index("Checkout Dependabot head"))

    def test_privileged_push_never_checks_out_or_runs_pr_code(self):
        """#7035: no pull_request_target; the BOT_TOKEN half is a workflow_run that applies a validated patch."""
        compute = (self.ROOT / ".github/workflows/setup-lock-pins.yml").read_text(encoding="utf-8")
        self.assertNotIn("pull_request_target", compute)
        self.assertNotIn("secrets.", compute)
        push = (self.ROOT / ".github/workflows/setup-lock-pins-push.yml").read_text(encoding="utf-8")
        self.assertIn("workflow_run:", push)
        self.assertNotIn("ref:", push)
        self.assertIn("SetupPlanner", push)
        self.assertIn("core.hooksPath /dev/null", push)
        self.assertIn("refresh_setup_lock_pins.py --root . --check", push)
        self.assertIn("rewrite_npm_lock_advisories.py --root . --check", push)
        self.assertIn(
            "appium(-ios|-windows)?/package-lock\\.json",
            push,
        )
        self.assertNotIn("head/scripts", push)
        refresh = compute.split("Refresh pins with the base script", 1)[1]
        self.assertLess(
            refresh.index("rewrite_npm_lock_advisories.py --root head --write"),
            refresh.index("refresh_setup_lock_pins.py --root head --write"),
        )
        self.assertIn("base/scripts/ci/rewrite_npm_lock_advisories.py", refresh)

    def test_check_job_skips_dependabot_prs(self) -> None:
        text = (self.ROOT / ".github/workflows/setup-lock-pins.yml").read_text(encoding="utf-8")
        self.assertIn("dependabot[bot]", text)
        self.assertIn("github.event.pull_request.user.login != 'dependabot[bot]'", text)


TARBALL = b"fixture tarball bytes"
TARBALL_SHA256 = hashlib.sha256(TARBALL).hexdigest()
TARBALL_INTEGRITY = "sha512-" + __import__("base64").b64encode(hashlib.sha512(TARBALL).digest()).decode("ascii")
URL = "https://registry.npmjs.org/demo/-/demo-2.0.0.tgz"


class RefreshSetupPackagePinsTest(unittest.TestCase):
    """#6381: planner version, tarball SHA-256 and size pins follow the bundled manifests."""

    def setUp(self):
        temporary = tempfile.TemporaryDirectory()
        self.addCleanup(temporary.cleanup)
        self.root = Path(temporary.name)
        for bundle in ("one", "two"):
            self._bundle(bundle, "2.0.0", URL, TARBALL_INTEGRITY)
        (self.root / "A.java").write_text(
            'class A {\n    public static final String DEMO_VERSION = "1.0.0";\n'
            f'    private static final String DEMO_SHA256 =\n            "{OLD}";\n'
            "    private static final long DEMO_ARTIFACT_BYTES = 1_234L;\n}\n",
            encoding="utf-8",
        )
        (self.root / "B.java").write_text(
            f'class B {{\n    private static final String DEMO_SHA256 = "{OLD}";\n}}\n', encoding="utf-8"
        )
        self.pins = (
            pins.PackagePin("demo", ("one", "two"), ("A.java", "DEMO_VERSION"),
                            (("A.java", "DEMO_SHA256"), ("B.java", "DEMO_SHA256")), ("A.java", "DEMO_ARTIFACT_BYTES")),
        )
        self.fetched = []

    def _bundle(self, name, version, resolved, integrity, manifest_version=None):
        directory = self.root / name
        directory.mkdir(exist_ok=True)
        (directory / "package.json").write_text(
            '{"dependencies": {"demo": "%s"}}' % (manifest_version or version), encoding="utf-8")
        (directory / "package-lock.json").write_text(
            '{"packages": {"": {"dependencies": {"demo": "%s"}}, "node_modules/demo": '
            '{"version": "%s", "resolved": "%s", "integrity": "%s"}}}'
            % (manifest_version or version, version, resolved, integrity), encoding="utf-8")

    def fetch(self, url):
        self.fetched.append(url)
        return TARBALL

    def test_check_reports_version_drift_offline_with_fingerprint(self):
        drift = pins.refresh_packages(self.root, self.pins, write=False, fetch=self.fetch)
        self.assertEqual(1, len(drift))
        self.assertIn(pins.PACKAGE_FINGERPRINT, drift[0])
        self.assertIn("1.0.0 -> 2.0.0", drift[0])
        self.assertEqual([], self.fetched)

    def test_write_rewrites_version_every_digest_copy_and_size_from_verified_tarball(self):
        pins.refresh_packages(self.root, self.pins, write=True, fetch=self.fetch)
        a = (self.root / "A.java").read_text(encoding="utf-8")
        b = (self.root / "B.java").read_text(encoding="utf-8")
        self.assertEqual([URL], self.fetched)
        self.assertIn('DEMO_VERSION = "2.0.0";', a)
        self.assertIn(f'DEMO_SHA256 =\n            "{TARBALL_SHA256}";', a)
        self.assertIn(f"DEMO_ARTIFACT_BYTES = {len(TARBALL)}L;", a)
        self.assertIn(f'DEMO_SHA256 = "{TARBALL_SHA256}";', b)
        self.assertEqual([], pins.refresh_packages(self.root, self.pins, write=False, fetch=self.fetch,
                                                   verify_artifacts=True))

    def test_tarball_not_matching_lockfile_integrity_is_rejected_and_nothing_written(self):
        before = (self.root / "A.java").read_text(encoding="utf-8")
        with self.assertRaises(pins.PinError):
            pins.refresh_packages(self.root, self.pins, write=True, fetch=lambda url: b"tampered")
        self.assertEqual(before, (self.root / "A.java").read_text(encoding="utf-8"))

    def test_bundles_disagreeing_on_a_shared_package_version_is_an_error(self):
        self._bundle("two", "2.0.1", URL, TARBALL_INTEGRITY)
        with self.assertRaises(pins.PinError):
            pins.refresh_packages(self.root, self.pins, write=False, fetch=self.fetch)

    def test_manifest_and_lock_disagreeing_is_an_error(self):
        self._bundle("one", "2.0.0", URL, TARBALL_INTEGRITY, manifest_version="2.0.1")
        with self.assertRaises(pins.PinError):
            pins.refresh_packages(self.root, self.pins, write=False, fetch=self.fetch)

    def test_non_registry_tarball_url_is_rejected(self):
        for bundle in ("one", "two"):
            self._bundle(bundle, "2.0.0", "https://evil.example/demo-2.0.0.tgz", TARBALL_INTEGRITY)
        with self.assertRaises(pins.PinError):
            pins.refresh_packages(self.root, self.pins, write=True, fetch=self.fetch)
        self.assertEqual([], self.fetched)

    def test_tarball_url_other_than_the_planner_download_is_rejected(self):
        other = "https://registry.npmjs.org/other/-/other-2.0.0.tgz"
        for bundle in ("one", "two"):
            self._bundle(bundle, "2.0.0", other, TARBALL_INTEGRITY)
        with self.assertRaises(pins.PinError):
            pins.refresh_packages(self.root, self.pins, write=True, fetch=self.fetch)
        self.assertEqual([], self.fetched)

    def test_version_that_could_break_out_of_the_java_literal_is_rejected(self):
        for bundle in ("one", "two"):
            self._bundle(bundle, '2.0.0\\"; int x = 1; //', URL, TARBALL_INTEGRITY)
        with self.assertRaises(pins.PinError):
            pins.refresh_packages(self.root, self.pins, write=True, fetch=self.fetch)

    def test_verify_artifacts_reports_digest_drift_at_an_unchanged_version(self):
        pins.refresh_packages(self.root, self.pins, write=True, fetch=self.fetch)
        b = self.root / "B.java"
        b.write_text(b.read_text(encoding="utf-8").replace(TARBALL_SHA256, OLD), encoding="utf-8")
        drift = pins.refresh_packages(self.root, self.pins, write=False, fetch=self.fetch, verify_artifacts=True)
        self.assertEqual(1, len(drift))
        self.assertIn("B.java DEMO_SHA256", drift[0])

    def test_main_check_fails_on_package_drift_and_write_fixes_it(self):
        with redirect_stdout(io.StringIO()):
            self.assertEqual(1, pins.main(["--root", str(self.root), "--check"], (), self.pins, self.fetch))
            self.assertEqual(0, pins.main(["--root", str(self.root), "--write"], (), self.pins, self.fetch))
            self.assertEqual(0, pins.main(["--root", str(self.root), "--check"], (), self.pins, self.fetch))

    def test_repository_package_pins_cover_every_bundled_top_level_dependency(self):
        import json
        resources = pins.ROOT / pins._RESOURCES
        bundled = {(path.parent.relative_to(pins.ROOT).as_posix(), name)
                   for path in resources.glob("*/package.json")
                   for name in json.loads(path.read_text(encoding="utf-8"))["dependencies"]}
        pinned = {(bundle, pin.package) for pin in pins.PACKAGE_PINS for bundle in pin.bundles}
        self.assertEqual(bundled, pinned)

    def test_repository_package_pins_match_the_bundled_manifests(self):
        self.assertEqual([], pins.refresh_packages(pins.ROOT, pins.PACKAGE_PINS, write=False,
                                                   fetch=self.fetch))
        self.assertEqual([], self.fetched)

    def test_check_job_verifies_tarball_pins_against_the_lockfiles(self):
        text = (pins.ROOT / ".github/workflows/setup-lock-pins.yml").read_text(encoding="utf-8")
        self.assertIn("refresh_setup_lock_pins.py --check --verify-artifacts", text)
        self.assertIn("'shaft-infrastructure/src/main/resources/com/shaft/infrastructure/**/package.json'", text)


if __name__ == "__main__":
    unittest.main()
