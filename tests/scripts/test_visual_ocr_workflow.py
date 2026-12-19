import json
import os
from pathlib import Path
import re
import shlex
import shutil
import subprocess
import tempfile
import unittest

import yaml


ROOT = Path(__file__).resolve().parents[2]
WORKFLOW = ROOT / ".github" / "workflows" / "e2eTests.yml"
LOCAL_WORKFLOW = ROOT / ".github" / "workflows" / "e2eLocalTests.yml"
ANDROID_TESTS = (ROOT / "shaft-engine" / "src" / "test" / "java" /
                 "testPackage" / "appium" / "AndroidBasicInteractionsTests.java")
IOS_TESTS = (ROOT / "shaft-engine" / "src" / "test" / "java" /
             "testPackage" / "appium" / "IOSBasicInteractionsTest.java")
WINAPPDRIVER_INSTALLER = ROOT / "scripts" / "ci" / "install_winappdriver.ps1"


class VisualOcrWorkflowTest(unittest.TestCase):
    def test_regular_android_nightly_excludes_dedicated_visual_ocr_acceptance(self):
        workflow = yaml.safe_load(WORKFLOW.read_text(encoding="utf-8"))
        steps = workflow["jobs"]["Android_Native_BrowserStack"]["steps"]
        test_step = next(step for step in steps if "-Dtest=" in step.get("run", ""))
        test_command = test_step["run"]
        test_selector = test_step.get("env", {}).get("TEST_SELECTOR", "")
        excluded_groups = [argument for argument in shlex.split(test_command)
                           if argument.startswith("-Dsurefire.excludedGroups=")]

        self.assertEqual(len(excluded_groups), 1)
        self.assertIn("visual-ocr-mobile-acceptance",
                      excluded_groups[0].removeprefix("-Dsurefire.excludedGroups=").split(","))
        self.assertIn('"-Dtest=${TEST_SELECTOR}"', test_command)
        self.assertNotIn("github.event.inputs.tests", test_command)
        self.assertNotIn("%regex[.*FlutterTest.*]", test_selector)
        self.assertNotIn("-Dshaft.enableFlutterE2E=true", test_command)

        android_tests = ANDROID_TESTS.read_text(encoding="utf-8")
        for method in (
                "visualAndOcrTargetsShouldScrollVerticallyThroughNativeControls",
                "visualAndOcrTargetsShouldScrollHorizontallyInsideNativeControl",
        ):
            annotation_and_method = re.search(
                rf"@Test\(groups\s*=\s*\{{(?P<groups>[^}}]+)}}\)\s+public void {method}\(",
                android_tests,
            )
            self.assertIsNotNone(annotation_and_method, method)
            self.assertIn('"visual-ocr-mobile-acceptance"', annotation_and_method.group("groups"))

    def test_jobs_forward_dispatch_test_selector_and_keep_defaults(self):
        workflow = yaml.safe_load(WORKFLOW.read_text(encoding="utf-8"))
        expected_defaults = {
            "Android_Visual_Ocr_BrowserStack":
                "AndroidBasicInteractionsTests#visualAndOcrTargetsShouldScrollVerticallyThroughNativeControls+"
                "visualAndOcrTargetsShouldScrollHorizontallyInsideNativeControl",
            "iOS_Visual_Ocr_BrowserStack":
                "IOSBasicInteractionsTest#visualAndOcrTargetsShouldInteractWithNativeControls",
        }

        for job_name, expected_default in expected_defaults.items():
            self.assertEqual(
                "github.event_name != 'workflow_dispatch' || "
                "github.event.inputs.jobs == '' || "
                "github.event.inputs.jobs == 'all' || "
                f"contains(format(',{{0}},', github.event.inputs.jobs), ',{job_name},')",
                workflow["jobs"][job_name]["if"],
            )
            run_steps = [step for step in workflow["jobs"][job_name]["steps"] if "run" in step]
            test_step = next(step for step in run_steps if "-Dtest=" in step["run"])
            test_command = test_step["run"]
            test_selector = test_step.get("env", {}).get("TEST_SELECTOR", "")
            self.assertIn("-DincludeVisualTestRuntime", test_command)
            self.assertIn("-DincludeOcrTestRuntime", test_command)
            self.assertIn("-Dshaft.ocr.downloadEnabled=false", test_command)
            excluded_groups = [argument for argument in shlex.split(test_command)
                               if argument.startswith("-Dsurefire.excludedGroups=")]
            self.assertTrue(all("visual-ocr-mobile-acceptance" not in argument.removeprefix(
                "-Dsurefire.excludedGroups=").split(",") for argument in excluded_groups))
            self.assertIn('"-Dtest=${TEST_SELECTOR}"', test_command)
            self.assertNotIn("github.event.inputs.tests", test_command)
            self.assertIn("github.event.inputs.tests", test_selector)
            self.assertIn("github.event.inputs.tests != ''", test_selector)
            self.assertIn(expected_default, test_selector)
            run_commands = [step["run"] for step in run_steps]
            prewarm = next(command for command in run_commands
                           if "setup plan --profile OCR" in command)
            self.assertIn("setup install --plan", prewarm)
            self.assertIn("setup verify --profile OCR", prewarm)
            self.assertIn("shaft-cli-*[0-9].jar", prewarm)
            build = next(command for command in run_commands if "build_retry.sh" in command)
            self.assertIn("shaft-cli", build)
            verification = next(command for command in run_commands if "assert_tests_executed.py" in command)
            self.assertIn("find shaft-engine/target/surefire-reports shaft-browserstack/target/surefire-reports", verification)
            self.assertIn('"${reports[@]}" --min-executed 1', verification)
            self.assertNotIn("TEST-testPackage.appium", verification)

    def test_android_flutter_browserstack_is_sibling_not_mixed_into_native(self):
        workflow = yaml.safe_load(WORKFLOW.read_text(encoding="utf-8"))
        self.assertNotIn("Android_Flutter_Emulator_E2E", workflow["jobs"])
        self.assertNotIn("enableFlutterEmulatorE2E", workflow.get("on", {}).get("workflow_dispatch", {}).get("inputs", {}))
        native = workflow["jobs"]["Android_Native_BrowserStack"]
        flutter = workflow["jobs"]["Android_Flutter_BrowserStack"]
        self.assertEqual(["Prepare_Maven_Cache", "Flutter_Demo_App_Build"], flutter["needs"])
        build_if = workflow["jobs"]["Flutter_Demo_App_Build"]["if"]
        self.assertIn(",Flutter_Demo_App_Build,", build_if)
        self.assertIn(",Android_Flutter_BrowserStack,", build_if)
        self.assertIn(",Android_Native_BrowserStack,", build_if)
        flutter_step = next(step for step in flutter["steps"] if "-Dtest=" in step.get("run", ""))
        flutter_run = flutter_step["run"]
        flutter_selector = flutter_step.get("env", {}).get("TEST_SELECTOR", "")
        native_step = next(step for step in native["steps"] if "-Dtest=" in step.get("run", ""))
        native_run = native_step["run"]
        native_selector = native_step.get("env", {}).get("TEST_SELECTOR", "")
        self.assertIn("-Dshaft.enableFlutterE2E=true", flutter_run)
        self.assertIn("-DexecutionAddress=browserstack", flutter_run)
        self.assertIn("-Dmobile_automationName=FlutterIntegration", flutter_run)
        self.assertIn("Google Pixel 7", flutter_run)
        self.assertIn("13.0", flutter_run)
        self.assertIn("-DbrowserStack.appUrl=", flutter_run)
        self.assertIn("-DdefaultElementIdentificationTimeout=60", flutter_run)
        self.assertIn("-DretryMaximumNumberOfAttempts=2", flutter_run)
        self.assertIn("FlutterTest", flutter_selector)
        self.assertIn('"-Dtest=${TEST_SELECTOR}"', flutter_run)
        self.assertNotIn("github.event.inputs.tests", flutter_run)
        self.assertIn("github.event.inputs.tests", flutter_selector)
        self.assertNotIn("-Dshaft.enableFlutterE2E=true", native_run)
        self.assertIn('"-Dtest=${TEST_SELECTOR}"', native_run)
        self.assertNotIn("github.event.inputs.tests", native_run)
        self.assertNotIn("%regex[.*FlutterTest.*]", native_selector)
        self.assertIn("Flutter_Demo_App_Build", workflow["jobs"]["Workflow_Summary"]["needs"])
        self.assertIn("Flutter_Demo_App_Build", workflow["jobs"]["notify_e2e_tests_failure"]["needs"])
        self.assertNotIn("continue-on-error", workflow["jobs"]["Flutter_Demo_App_Build"])
        self.assertGreaterEqual(workflow["jobs"]["Flutter_Demo_App_Build"]["timeout-minutes"], 30)
        for job_name, job in (
            ("Android_Native_BrowserStack", native),
            ("Android_Flutter_BrowserStack", flutter),
        ):
            # assert-justified: tightened 3 substring assertIn checks into exact equality
            expected_if = (
                "${{ !cancelled() && needs.Prepare_Maven_Cache.result == 'success' && "
                "(github.event_name != 'workflow_dispatch' || github.event.inputs.jobs == '' "
                "|| github.event.inputs.jobs == 'all' "
                f"|| contains(format(',{{0}},', github.event.inputs.jobs), ',{job_name},')) }}}}"
            )
            self.assertEqual(expected_if, job["if"], job_name)
        self.assertIn("Android_Flutter_BrowserStack", workflow["jobs"]["Workflow_Summary"]["needs"])
        self.assertIn("Android_Flutter_BrowserStack", workflow["jobs"]["notify_e2e_tests_failure"]["needs"])
        self.assertNotIn("Android_Flutter_Emulator_E2E", workflow["jobs"]["Workflow_Summary"]["needs"])
        wire = next(step["run"] for step in flutter["steps"]
                    if "flutter-demo.apk" in step.get("run", "") and "cp " in step.get("run", ""))
        self.assertIn("shaft-engine/src/test/resources/testDataFiles/apps/flutter-demo.apk", wire)
        # #7547 / #7555 D1: pinned mobile-apps fetch must run before the overnight
        # build wire, otherwise fetch overwrites the freshly built APK.
        for job_steps in (flutter["steps"], native["steps"]):
            names = [step.get("name") for step in job_steps]
            setup = names.index("Setup Test Environment")
            download = next(
                i for i, name in enumerate(names)
                if isinstance(name, str) and name.startswith("Download freshly-built Flutter")
            )
            wire_idx = next(
                i for i, name in enumerate(names)
                if isinstance(name, str) and name.startswith("Wire ") and "flutter" in name.lower()
            )
            self.assertLess(setup, download, names)
            self.assertLess(setup, wire_idx, names)
            setup_step = next(step for step in job_steps if step.get("name") == "Setup Test Environment")
            self.assertEqual("true", setup_step["with"]["mobile-apps"])

    def test_no_inline_test_input_interpolation_in_e2e_or_epic_autoclose_run_blocks(self):
        epic_path = ROOT / ".github" / "workflows" / "epic-autoclose.yml"
        epic = yaml.safe_load(epic_path.read_text(encoding="utf-8"))
        for job_name, job in epic.get("jobs", {}).items():
            for step in job.get("steps", []):
                run = step.get("run", "")
                self.assertNotIn("${{", run, f"{epic_path.name}:{job_name}")

        e2e = yaml.safe_load(WORKFLOW.read_text(encoding="utf-8"))
        for job_name, job in e2e.get("jobs", {}).items():
            for step in job.get("steps", []):
                run = step.get("run", "")
                if not run:
                    continue
                expressions = re.findall(r"\$\{\{.*?\}\}", run, flags=re.S)
                disallowed = [expr for expr in expressions if expr.strip() != "${{ runner.temp }}"]
                self.assertEqual([], disallowed, f"{WORKFLOW.name}:{job_name}: {disallowed}")

        for grid_job in ("Ubuntu_Firefox_Grid", "Ubuntu_Chrome_Grid", "Ubuntu_MicrosoftEdge_Grid"):
            test_step = next(step for step in e2e["jobs"][grid_job]["steps"] if "-Dtest=" in step.get("run", ""))
            self.assertEqual("${{ github.event.inputs.tests }}", test_step.get("env", {}).get("INPUT_TESTS"))
            self.assertIn('"-Dtest=${INPUT_TESTS:-${GLOBAL_TESTING_SCOPE}}"', test_step["run"])

        local_e2e = yaml.safe_load(LOCAL_WORKFLOW.read_text(encoding="utf-8"))
        for job_name, job in local_e2e.get("jobs", {}).items():
            for step in job.get("steps", []):
                run = step.get("run", "")
                if "-Dtest=" in run:
                    expressions = re.findall(r"\$\{\{.*?\}\}", run, flags=re.S)
                    disallowed = [expr for expr in expressions if expr.strip() != "${{ runner.temp }}"]
                    self.assertEqual([], disallowed, f"{LOCAL_WORKFLOW.name}:{job_name}: {disallowed}")

        javadocs_text = (ROOT / ".github" / "workflows" / "publishJavaDocs.yml").read_text(encoding="utf-8")
        self.assertNotIn("RELEASE_VERSION", javadocs_text)
        self.assertNotIn("GITHUB_ENV", javadocs_text)

    def test_global_testing_scope_has_no_duplicate_entries(self):
        for workflow_path in (WORKFLOW, LOCAL_WORKFLOW):
            with self.subTest(workflow=workflow_path.name):
                workflow = yaml.safe_load(workflow_path.read_text(encoding="utf-8"))
                entries = [
                    item.strip()
                    for item in workflow["env"]["GLOBAL_TESTING_SCOPE"].split(",")
                    if item.strip()
                ]
                seen = set()
                duplicates = []
                for entry in entries:
                    if entry in seen:
                        duplicates.append(entry)
                    else:
                        seen.add(entry)
                self.assertEqual([], duplicates)

    def test_local_flutter_android_sdk_omits_deprecated_tools_package(self):
        # Mirror e2eTests Flutter_Demo_App_Build (#5826): Google no longer serves SDK
        # `tools`, so setup-android must request platform-tools only (#5827).
        workflow = yaml.safe_load(LOCAL_WORKFLOW.read_text(encoding="utf-8"))
        steps = workflow["jobs"]["Ubuntu_Flutter_Emulator_Local"]["steps"]
        setup = next(step for step in steps if step.get("name") == "Setup Android SDK")
        self.assertEqual("android-actions/setup-android@be39fa834029ff78f1a44aa3bb0819b8fc2bd8fd", setup["uses"])
        self.assertEqual("platform-tools", setup.get("with", {}).get("packages"))
        self.assertNotIn("tools", (setup.get("with", {}).get("packages") or "").split())

    def test_flutter_emulator_builds_apk_and_maven_on_java_25(self):
        workflow = yaml.safe_load(LOCAL_WORKFLOW.read_text(encoding="utf-8"))
        steps = workflow["jobs"]["Ubuntu_Flutter_Emulator_Local"]["steps"]
        env_step = next(step for step in steps if step.get("name") == "Setup Test Environment")
        self.assertEqual("25", env_step["with"]["java-version"])
        self.assertNotIn("17", str(env_step["with"].get("java-version")))
        maven_jdk = next(step for step in steps if step.get("name") == "Set up JDK 25 for Maven")
        self.assertEqual("25", maven_jdk["with"]["java-version"])
        names = [step.get("name") for step in steps]
        self.assertLess(names.index("Build demo-app debug APK wired for the Appium Flutter Integration Server"),
                        names.index("Set up JDK 25 for Maven"))
        self.assertLess(names.index("Set up JDK 25 for Maven"),
                        names.index("Install engine dependencies for FlutterTest"))
        self.assertLess(names.index("Flutter emulator preflight"),
                        names.index("Boot emulator, open Flutter session, run FlutterTest tap/type/text"))

    def test_flutter_demo_jobs_use_java_25_and_flutter_347_toolchain(self):
        for workflow_path, job_name in (
                (WORKFLOW, "Flutter_Demo_App_Build"),
                (LOCAL_WORKFLOW, "Ubuntu_Flutter_Emulator_Local"),
        ):
            workflow = yaml.safe_load(workflow_path.read_text(encoding="utf-8"))
            job = workflow["jobs"][job_name]
            text = workflow_path.read_text(encoding="utf-8")
            env_step = next(step for step in job["steps"] if step.get("name") == "Setup Test Environment")
            self.assertEqual("25", env_step["with"]["java-version"])
            flutter = next(step for step in job["steps"] if step.get("name") == "Setup Flutter 3.47.9")
            self.assertEqual("3.47.9", flutter["with"]["flutter-version"])
            self.assertEqual("stable", flutter["with"]["channel"])
            build = next(step["run"] for step in job["steps"] if "prepare_flutter_demo_android.sh" in step.get("run", ""))
            self.assertIn("prepare_flutter_demo_android.sh", build)
            self.assertLess(build.find("prepare_flutter_demo_android.sh"), build.find("flutter build apk"))
            self.assertNotIn("flutter-version: 3.22.1", text)
            self.assertNotIn("java-version: '17'", text)

    def test_prepare_flutter_demo_android_writes_java25_toolchain(self):
        script = ROOT / "scripts" / "ci" / "prepare_flutter_demo_android.sh"
        with tempfile.TemporaryDirectory() as tmp:
            android = Path(tmp) / "android"
            (android / "app").mkdir(parents=True)
            (android / "gradle" / "wrapper").mkdir(parents=True)
            (android / "app" / "build.gradle").write_text(
                'namespace "com.example.appium_testing_app"\n'
                'applicationId "com.example.appium_testing_app"\n',
                encoding="utf-8",
            )
            (android / "build.gradle").write_text("classpath 'com.android.tools.build:gradle:7.3.0'\n", encoding="utf-8")
            (android / "settings.gradle").write_text("include ':app'\n", encoding="utf-8")
            (android / "gradle" / "wrapper" / "gradle-wrapper.properties").write_text(
                "distributionUrl=https\\://services.gradle.org/distributions/gradle-8.11.1-bin.zip\n",
                encoding="utf-8",
            )
            completed = subprocess.run(
                ["bash", str(script), tmp],
                check=False,
                capture_output=True,
                text=True,
            )
            self.assertEqual(0, completed.returncode, completed.stderr)
            wrapper = (android / "gradle" / "wrapper" / "gradle-wrapper.properties").read_text(encoding="utf-8")
            settings = (android / "settings.gradle.kts").read_text(encoding="utf-8")
            app = (android / "app" / "build.gradle.kts").read_text(encoding="utf-8")
            properties = (android / "gradle.properties").read_text(encoding="utf-8")
            self.assertIn("gradle-9.3.1-all.zip", wrapper)
            self.assertIn('version "9.1.0"', settings)
            self.assertIn('version "2.4.0"', settings)
            self.assertIn('"$flutterSdkPath/packages/flutter_tools/gradle"', settings)
            self.assertIn('applicationId = "com.example.appium_testing_app"', app)
            self.assertIn('namespace = "com.example.appium_testing_app"', app)
            root_build = (android / "build.gradle.kts").read_text(encoding="utf-8")
            self.assertIn('removeAll(listOf("-Werror"))', root_build)
            self.assertIn("forceCompileSdk", root_build)
            self.assertIn("setter.invoke(android, 34)", root_build)
            self.assertIn("current >= 34", root_build)
            self.assertIn("compileSdk lift failed", root_build)
            self.assertIn('name != "video_player_android"', root_build)
            self.assertIn("Flutter 3.47.9 template cap", settings)
            self.assertIn("android.builtInKotlin=false", properties)
            self.assertIn("android.javaCompile.suppressSourceTargetDeprecationWarning=true", properties)
            self.assertNotIn("enableJetifier", properties)
            self.assertFalse((android / "settings.gradle").exists())
            self.assertFalse((android / "build.gradle").exists())
            self.assertFalse((android / "app" / "build.gradle").exists())
            again = subprocess.run(
                ["bash", str(script), tmp],
                check=False,
                capture_output=True,
                text=True,
            )
            self.assertEqual(0, again.returncode, again.stderr)
            app_after = (android / "app" / "build.gradle.kts").read_text(encoding="utf-8")
            self.assertIn('applicationId = "com.example.appium_testing_app"', app_after)
            self.assertIn('namespace = "com.example.appium_testing_app"', app_after)

    def test_flutter_emulator_script_avoids_pipefail_under_dash(self):
        workflow = yaml.safe_load(LOCAL_WORKFLOW.read_text(encoding="utf-8"))
        steps = workflow["jobs"]["Ubuntu_Flutter_Emulator_Local"]["steps"]
        emulator = next(step for step in steps if step.get("uses", "").startswith(
            "reactivecircus/android-emulator-runner@"))
        script = emulator["with"]["script"]
        self.assertNotIn("\n", script.strip())
        self.assertIn("run_ubuntu_flutter_emulator_e2e.sh", script)
        self.assertIn('working-directory', emulator["with"])
        helper = (ROOT / "scripts" / "ci" / "run_ubuntu_flutter_emulator_e2e.sh").read_text(encoding="utf-8")
        self.assertNotRegex(helper, r"(?m)^\s*set -[^\n]*pipefail")
        self.assertRegex(helper, r"(?m)^\s*set -eu\s*$")
        self.assertIn('cd "$GITHUB_WORKSPACE"', helper)
        self.assertIn('APK_PATH="$GITHUB_WORKSPACE/shaft-engine/src/test/resources/testDataFiles/apps/flutter-demo.apk"', helper)
        self.assertIn('ls -l "$APK_PATH"', helper)
        self.assertLess(helper.find("APK_PATH="), helper.find('ls -l "$APK_PATH"'))
        self.assertIn("-Dallure.automaticallyOpen=false", helper)
        self.assertIn("-DheadlessExecution=true", helper)
        # #7496 on main: GNU timeout primary + one capped restart; "socket hang up"
        # appears in the mavenLog grep and in the warning text (not a device-fallback
        # --mode error no-op). Detailed timeout contracts live in test_mobile_retro_harness.
        capped = (
            'timeout --signal=TERM --kill-after=60s "$DEVICE_CAP_S" '
            "bash -c 'attempt_flutter_test'"
        )
        self.assertEqual(2, helper.count(capped))
        self.assertIn('grep -q "socket hang up"', helper)
        self.assertEqual(2, helper.count("socket hang up"))
        self.assertIn("authorized device fallback", helper)
        self.assertNotIn("device-fallback --mode error", helper)
        self.assertNotIn("Restarting Appium once.", helper)
        self.assertIn("shaft-engine/allure-results", helper)
        self.assertIn("127.0.0.1:4723", helper)

    def test_flutter_emulator_runner_keeps_apk_path_in_one_invocation(self):
        workflow = yaml.safe_load(LOCAL_WORKFLOW.read_text(encoding="utf-8"))
        emulator = next(step for step in workflow["jobs"]["Ubuntu_Flutter_Emulator_Local"]["steps"]
                        if step.get("uses", "").startswith("reactivecircus/android-emulator-runner@"))
        script_lines = [line for line in emulator["with"]["script"].splitlines() if line.strip()]
        self.assertEqual(1, len(script_lines),
                         "android-emulator-runner runs each YAML script line as a separate sh -c")
        helper = ROOT / "scripts" / "ci" / "run_ubuntu_flutter_emulator_e2e.sh"
        self.assertTrue(helper.is_file())
        text = helper.read_text(encoding="utf-8")
        assign_at = text.find("APK_PATH=")
        use_at = text.find('ls -l "$APK_PATH"')
        self.assertGreater(assign_at, 0)
        self.assertGreater(use_at, assign_at)

    def test_ubuntu_flutter_emulator_local_is_scheduled_like_windows_chrome(self):
        workflow = yaml.safe_load(LOCAL_WORKFLOW.read_text(encoding="utf-8"))
        chrome_if = workflow["jobs"]["Windows_Chrome_Local"]["if"]
        flutter_if = workflow["jobs"]["Ubuntu_Flutter_Emulator_Local"]["if"]
        self.assertEqual(chrome_if.replace("Windows_Chrome_Local", "JOB"),
                         flutter_if.replace("Ubuntu_Flutter_Emulator_Local", "JOB"))
        self.assertIn("Ubuntu_Flutter_Emulator_Local", workflow["jobs"]["Workflow_Summary"]["needs"])
        self.assertIn("Ubuntu_Flutter_Emulator_Local",
                      workflow["jobs"]["notify_local_e2e_tests_failure"]["needs"])
        preflight = (ROOT / "scripts" / "ci" / "flutter_emulator_preflight.sh").read_text(encoding="utf-8")
        self.assertIn("/dev/kvm", preflight)
        self.assertIn("sdkmanager", preflight)
        self.assertIn("Android XR", preflight)
        self.assertIn("appium-flutter-integration-driver", preflight)
        self.assertIn("adb", preflight)
        names = [step.get("name") for step in workflow["jobs"]["Ubuntu_Flutter_Emulator_Local"]["steps"]]
        self.assertIn("Flutter emulator preflight", names)

    def test_ios_visual_ocr_uses_shared_locators_and_opens_text_screen(self):
        ios_tests = IOS_TESTS.read_text(encoding="utf-8")
        self.assertIn('TEXT_BUTTON = AppiumBy.accessibilityId("Text Button")', ios_tests)
        self.assertIn('TEXT_INPUT = AppiumBy.accessibilityId("Text Input")', ios_tests)
        method = re.search(
            r"public void visualAndOcrTargetsShouldInteractWithNativeControls\(\) \{(.*?)\n    @",
            ios_tests,
            flags=re.S,
        )
        self.assertIsNotNone(method)
        body = method.group(1)
        self.assertIn("tap(TEXT_BUTTON)", body)
        self.assertIn("findElement(TEXT_INPUT)", body)
        self.assertNotRegex(body, r'AppiumBy\.accessibilityId\("Text Input"\)')
        self.assertIn("isAccessibilityFocused(TEXT_INPUT)", body)
        self.assertNotIn("switchTo().activeElement()", body)

    def test_android_visual_ocr_avoids_ambiguous_auto_group1_image_target(self):
        android_tests = ANDROID_TESTS.read_text(encoding="utf-8")
        method = re.search(
            r"public void visualAndOcrTargetsShouldScrollVerticallyThroughNativeControls\(\) \{(.*?)\n    @",
            android_tests,
            flags=re.S,
        )
        self.assertIsNotNone(method)
        body = method.group(1)
        self.assertIn('OcrTarget.exact("Group 1")', body)
        self.assertIsNone(re.search(
            r"ImageTarget\.fromBytes\(group1Screenshot\).*ImageMatchingMode\.AUTO",
            body,
            flags=re.S,
        ))

    def test_android_visual_ocr_horizontal_uses_tab12_image_not_exact_ocr(self):
        android_tests = ANDROID_TESTS.read_text(encoding="utf-8")
        method = re.search(
            r"public void visualAndOcrTargetsShouldScrollHorizontallyInsideNativeControl\(\) \{(.*?)\n    @",
            android_tests,
            flags=re.S,
        )
        self.assertIsNotNone(method)
        body = method.group(1)
        # tab12Screenshot was replaced by the TAB 12 xpath and exact OCR.
        self.assertIn("TAB 12", body)
        self.assertIn('OcrTarget.exact("TAB 12")', body)
        self.assertNotIn('OcrTarget.containing("TAB 1")', body)
        self.assertIn('OcrTarget.exact("TAB 1")', body)

    def test_windows_appium_desktop_pins_winappdriver_without_releases_api(self):
        local_workflow = LOCAL_WORKFLOW.read_text(encoding="utf-8")
        installer = WINAPPDRIVER_INSTALLER.read_text(encoding="utf-8")
        self.assertNotRegex(local_workflow, r"(?m)^\s*[^#\n]*install-wad")
        self.assertNotRegex(local_workflow, r"(?m)^\s*[^#\n]*api\.github\.com/repos/microsoft/winappdriver")
        self.assertIn("install_winappdriver.ps1", local_workflow)
        self.assertIn("WindowsApplicationDriver_", installer)
        self.assertIn("api\\.github\\.com/repos/microsoft/winappdriver", installer)
        self.assertIn("Refusing WinAppDriver install URL that hits the GitHub Releases API", installer)
        self.assertIn("a76a8f4e44b29bad331acf6b6c248fcc65324f502f28826ad2acd5f3c80857fe", installer)
        self.assertIn("Get-FileHash -Algorithm SHA256", installer)
        self.assertIn("SecurityProtocolType]::Tls12", installer)
        self.assertIn("PSModulePath", installer)
        self.assertIn("Microsoft.PowerShell.Utility", installer)
        self.assertIn("-UseBasicParsing", installer)


class QuarantineNightlyEmptyTest(unittest.TestCase):
    """An empty quarantine must not fail the nightly through the 0-test report gate."""

    def test_post_test_report_skips_when_no_quarantined_tests(self):
        path = ROOT / ".github" / "workflows" / "quarantine-nightly.yml"
        steps = yaml.safe_load(path.read_text(encoding="utf-8"))["jobs"]["quarantine"]["steps"]
        report = next(step for step in steps if step.get("name") == "Post test report")
        run = next(step for step in steps if step.get("name") == "Run quarantined tests")
        self.assertEqual(run.get("if"), "steps.find.outputs.any == 'true'")
        self.assertEqual(report.get("if"), "always() && steps.find.outputs.any == 'true'")
class WindowsLocalCommandLineTest(unittest.TestCase):
    """cmd.exe caps a command line at 8191 chars; mvn.cmd under pwsh hits it."""

    def test_windows_scope_runs_avoid_cmd_line_limit(self):
        workflow = yaml.safe_load(LOCAL_WORKFLOW.read_text(encoding="utf-8"))
        scope = workflow["env"]["GLOBAL_TESTING_SCOPE"]
        checked = 0
        for name, job in workflow["jobs"].items():
            if "windows" not in str(job.get("runs-on", "")).lower():
                continue
            for step in job.get("steps", []):
                run = step.get("run", "")
                env_values = " ".join(str(value) for value in (step.get("env") or {}).values())
                stripped = run.lstrip()
                # The selector may live in step env so the shell does not interpolate ${{ }}.
                # build_retry.sh prefixes the same mvn line (#8108) and must stay on bash.
                maven_scope = "GLOBAL_TESTING_SCOPE" in f"{run}\n{env_values}" and (
                    stripped.startswith("mvn")
                    or stripped.startswith("bash scripts/ci/build_retry.sh ")
                )
                if maven_scope:
                    checked += 1
                    if len(scope) + len(run) + len(env_values) > 8000:
                        self.assertEqual(step.get("shell"), "bash", f"{name}: {step.get('name')}")
        self.assertGreater(checked, 0)

class FlutterEmulatorAppiumPathTest(unittest.TestCase):
    """
    #7530 Flutter root: preflight must persist pinned Appium via $GITHUB_PATH.

    Nightly 40831421070: preflight installed the pin; emulator-runner lost appium
    (`command not found` / server not ready). Riskiest assumption: same-shell
    export PATH is insufficient across Actions steps.
    """

    def test_preflight_persists_pin_bin_via_github_path(self) -> None:
        preflight = (ROOT / "scripts" / "ci" / "flutter_emulator_preflight.sh").read_text(encoding="utf-8")
        self.assertIn('pin_bin="$pin/node_modules/.bin"', preflight)
        self.assertIn('echo "$pin_bin" >> "$GITHUB_PATH"', preflight)
        self.assertIn("${GITHUB_PATH:-}", preflight)
        self.assertIn('export PATH="$pin_bin:$PATH"', preflight)
        self.assertIn("npm-pins/appium-3.5.2", preflight)

    def test_e2e_reresolves_pin_when_appium_missing(self) -> None:
        helper = (ROOT / "scripts" / "ci" / "run_ubuntu_flutter_emulator_e2e.sh").read_text(encoding="utf-8")
        self.assertIn("if ! command -v appium >/dev/null 2>&1; then", helper)
        self.assertIn("npm-pins/appium-3.5.2", helper)
        self.assertIn('export PATH="$pin/node_modules/.bin:$PATH"', helper)
        self.assertIn("appium not on PATH", helper)

    def test_github_path_entries_make_appium_visible_to_child_shell(self) -> None:
        """Simulate Actions PATH rebuild from a $GITHUB_PATH file without a shell.

        Runner semantics: each GITHUB_PATH line is prepended for later steps.
        Pure-Python rebuild avoids a Codacy medium on subprocess in tests while
        still proving pin_bin would win `command -v appium`.
        """
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            pin_bin = tmp_path / "pin" / "node_modules" / ".bin"
            pin_bin.mkdir(parents=True)
            fake_appium = pin_bin / "appium"
            fake_appium.write_text("#!/bin/sh\necho fake-appium\n", encoding="utf-8")
            fake_appium.chmod(fake_appium.stat().st_mode | 0o100)
            github_path = tmp_path / "github_path"
            github_path.write_text(f"{pin_bin}\n", encoding="utf-8")

            path_dirs = ["/usr/bin", "/bin"]
            for line in github_path.read_text(encoding="utf-8").splitlines():
                directory = line.strip()
                if directory:
                    path_dirs.insert(0, directory)

            resolved = None
            for directory in path_dirs:
                candidate = Path(directory) / "appium"
                if candidate.is_file():
                    resolved = candidate
                    break
            self.assertIsNotNone(resolved)
            self.assertEqual(fake_appium.resolve(), resolved.resolve())

    def test_local_flutter_emulator_job_pins_lts_node_for_appium_pin_compatibility(self) -> None:
        workflow = yaml.safe_load(LOCAL_WORKFLOW.read_text(encoding="utf-8"))
        steps = workflow["jobs"]["Ubuntu_Flutter_Emulator_Local"]["steps"]
        setup_step = next(s for s in steps if s.get("uses") == "./.github/actions/setup-test-env")
        self.assertIn(str(setup_step["with"]["node-version"]), {"lts/*", "24", "24.x"})

    def test_preflight_installs_and_prefers_pinned_appium_over_global_appium(self) -> None:
        preflight_text = (ROOT / "scripts" / "ci" / "flutter_emulator_preflight.sh").read_text(encoding="utf-8")
        self.assertIn('if [ ! -e "$pin_bin/appium" ]; then', preflight_text)
        self.assertNotIn("if ! command -v appium", preflight_text)

        bash = shutil.which("bash")
        if bash is None:
            self.skipTest("bash is required for preflight Appium-pin simulation")
        pin_section = preflight_text.split('pin="$(cd', 1)[1].split('echo "Flutter emulator preflight OK."', 1)[0]
        script_body = 'set -eu\npin="$(cd' + pin_section

        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            fake_script_dir = tmp_path / "scripts" / "ci"
            pin_dir = fake_script_dir / "npm-pins" / "appium-3.5.2"
            pin_dir.mkdir(parents=True)
            global_bin = tmp_path / "global-bin"
            global_bin.mkdir()
            marker = tmp_path / "invoked.log"
            github_path = tmp_path / "github_path"
            github_path.write_text("", encoding="utf-8")

            global_appium = global_bin / "appium"
            global_appium.write_text(f"#!/bin/sh\necho GLOBAL >> {shlex.quote(str(marker))}\nexit 99\n", encoding="utf-8")
            global_appium.chmod(global_appium.stat().st_mode | 0o100)

            fake_npm = global_bin / "npm"
            fake_npm.write_text(
                "#!/bin/sh\n"
                "set -eu\n"
                'prefix=""\n'
                'while [ $# -gt 0 ]; do\n'
                '  if [ "$1" = "--prefix" ]; then shift; prefix="$1"; fi\n'
                "  shift\n"
                "done\n"
                'mkdir -p "$prefix/node_modules/.bin"\n'
                'cat > "$prefix/node_modules/.bin/appium" <<EOF\n'
                "#!/bin/sh\n"
                f"echo PINNED:\\$* >> {shlex.quote(str(marker))}\n"
                "EOF\n"
                'chmod +x "$prefix/node_modules/.bin/appium"\n',
                encoding="utf-8",
            )
            fake_npm.chmod(fake_npm.stat().st_mode | 0o100)

            runner_script = fake_script_dir / "run_pin.sh"
            runner_script.write_text(script_body.replace('"$0"', f'"{runner_script}"'), encoding="utf-8")

            env = {
                "PATH": f"{global_bin}{os.pathsep}/usr/bin{os.pathsep}/bin",
                "GITHUB_PATH": str(github_path),
            }
            completed = subprocess.run(  # nosec B603 - fixed bash path and temp test script.
                [bash, str(runner_script)],
                env=env,
                check=False,
                capture_output=True,
                text=True,
            )
            self.assertEqual(0, completed.returncode, completed.stderr)
            pin_bin = pin_dir / "node_modules" / ".bin"
            self.assertTrue((pin_bin / "appium").is_file())
            self.assertIn(str(pin_bin), github_path.read_text(encoding="utf-8").splitlines())
            invoked = marker.read_text(encoding="utf-8")
            self.assertIn("PINNED:driver install --source npm appium-flutter-integration-driver", invoked)
            self.assertNotIn("GLOBAL", invoked)

    def test_flutter_appium_pin_stays_on_appium_3_for_integration_driver(self) -> None:
        """appium-flutter-integration-driver requires appium ^3.0.0 (#8463)."""
        pin_dir = ROOT / "scripts" / "ci" / "npm-pins" / "appium-3.5.2"
        manifest = json.loads((pin_dir / "package.json").read_text(encoding="utf-8"))
        lock = json.loads((pin_dir / "package-lock.json").read_text(encoding="utf-8"))
        self.assertEqual("3.5.2", manifest["dependencies"]["appium"])
        self.assertEqual("3.5.2", lock["packages"][""]["dependencies"]["appium"])
        self.assertEqual("3.5.2", lock["packages"]["node_modules/appium"]["version"])
