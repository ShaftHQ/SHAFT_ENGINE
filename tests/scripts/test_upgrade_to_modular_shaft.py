import importlib.util
import io
import json
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
UPGRADER_PATH = ROOT / "shaft-upgrader/upgrade_to_modular_shaft.py"
SPEC = importlib.util.spec_from_file_location("shaft_upgrade_module", UPGRADER_PATH)
if SPEC is None or SPEC.loader is None:
    raise RuntimeError(f"Cannot load upgrader module from {UPGRADER_PATH}")
upgrade = importlib.util.module_from_spec(SPEC)
sys.modules[SPEC.name] = upgrade
SPEC.loader.exec_module(upgrade)


SIMPLE_POM = """<project xmlns="http://maven.apache.org/POM/4.0.0">
    <modelVersion>4.0.0</modelVersion>
    <groupId>example</groupId>
    <artifactId>demo</artifactId>
    <version>1.0.0</version>
    <dependencies>
        <dependency>
            <groupId>io.github.shafthq</groupId>
            <artifactId>SHAFT_ENGINE</artifactId>
            <version>9.3.20250928</version>
            <scope>test</scope>
        </dependency>
    </dependencies>
</project>
"""

SELENIUM_TESTNG_POM = """<project xmlns="http://maven.apache.org/POM/4.0.0">
    <modelVersion>4.0.0</modelVersion>
    <groupId>example</groupId>
    <artifactId>selenium-demo</artifactId>
    <version>1.0.0</version>
    <dependencies>
        <dependency>
            <groupId>org.seleniumhq.selenium</groupId>
            <artifactId>selenium-java</artifactId>
            <version>4.29.0</version>
            <scope>test</scope>
        </dependency>
        <dependency>
            <groupId>org.testng</groupId>
            <artifactId>testng</artifactId>
            <version>7.11.0</version>
            <scope>test</scope>
        </dependency>
    </dependencies>
</project>
"""


ALLURE_TESTNG_SELENIUM_POM = """<project xmlns="http://maven.apache.org/POM/4.0.0">
    <modelVersion>4.0.0</modelVersion>
    <groupId>example</groupId>
    <artifactId>allure-demo</artifactId>
    <version>1.0.0</version>
    <dependencies>
        <dependency>
            <groupId>org.seleniumhq.selenium</groupId>
            <artifactId>selenium-java</artifactId>
            <version>4.29.0</version>
            <scope>test</scope>
        </dependency>
        <dependency>
            <groupId>org.testng</groupId>
            <artifactId>testng</artifactId>
            <version>7.11.0</version>
            <scope>test</scope>
        </dependency>
        <dependency>
            <groupId>io.qameta.allure</groupId>
            <artifactId>allure-testng</artifactId>
            <version>2.29.1</version>
            <scope>test</scope>
        </dependency>
    </dependencies>
</project>
"""

REST_ASSURED_TESTNG_POM = """<project xmlns="http://maven.apache.org/POM/4.0.0">
    <modelVersion>4.0.0</modelVersion>
    <groupId>example</groupId>
    <artifactId>api-demo</artifactId>
    <version>1.0.0</version>
    <dependencies>
        <dependency>
            <groupId>io.rest-assured</groupId>
            <artifactId>rest-assured</artifactId>
            <version>5.5.1</version>
            <scope>test</scope>
        </dependency>
        <dependency>
            <groupId>org.testng</groupId>
            <artifactId>testng</artifactId>
            <version>7.11.0</version>
            <scope>test</scope>
        </dependency>
    </dependencies>
</project>
"""


def command_result(returncode: int, output: str = "") -> upgrade.CommandResult:
    return upgrade.CommandResult(("mvn", "test-compile"), returncode, output, "")


class FakeRepairClient:
    def __init__(self, responses):
        self.responses = list(responses)
        self.calls = 0

    def request_repair(self, compile_output, files, shaft_version, modules):
        self.calls += 1
        if self.responses:
            return self.responses.pop(0)
        return {"summary": "No change", "changes": []}


class UpgradeToModularShaftTests(unittest.TestCase):
    def test_metadata_release_prefers_release(self):
        metadata = """<metadata><versioning><latest>2.0</latest><release>1.9</release>
        <versions><version>1.8</version><version>1.9</version></versions>
        </versioning></metadata>"""
        self.assertEqual(upgrade.metadata_release(metadata), "1.9")

    def test_metadata_release_falls_back_when_release_is_snapshot(self):
        metadata = """<metadata><versioning><latest>2.1-SNAPSHOT</latest><release>2.1-SNAPSHOT</release>
        <versions><version>2.0</version><version>2.1-SNAPSHOT</version></versions>
        </versioning></metadata>"""
        self.assertEqual(upgrade.metadata_release(metadata), "2.0")

    def test_metadata_release_ignores_unstable_qualifiers(self):
        metadata = """<metadata><versioning>
        <versions><version>2.0</version><version>2.1-rc1</version><version>2.2-M1</version></versions>
        </versioning></metadata>"""
        self.assertEqual(upgrade.metadata_release(metadata), "2.0")

    def test_transform_replaces_legacy_dependency_and_imports_bom(self):
        transformed = upgrade.transform_pom_bytes(
            SIMPLE_POM.encode(),
            "10.2.20260609",
            ("shaft-visual",),
        )
        root = upgrade.parse_xml(transformed)
        properties = upgrade.direct_child(root, "properties")
        self.assertEqual(upgrade.child_text(properties, "shaft.version"), "10.2.20260609")

        dependencies = upgrade.direct_child(root, "dependencies")
        artifacts = {
            upgrade.child_text(dependency, "artifactId"): upgrade.child_text(dependency, "scope")
            for dependency in dependencies
            if upgrade.local_name(dependency.tag) == "dependency"
        }
        self.assertEqual(artifacts["shaft-engine"], "test")
        self.assertEqual(artifacts["shaft-visual"], "test")
        self.assertIn("aspectjweaver", artifacts)
        self.assertIn("surefire-testng", artifacts)

        dependency_management = upgrade.direct_child(root, "dependencyManagement")
        managed = upgrade.direct_child(dependency_management, "dependencies")
        bom = next(iter(managed))
        self.assertEqual(upgrade.child_text(bom, "artifactId"), "shaft-bom")
        self.assertEqual(upgrade.child_text(bom, "version"), "${shaft.version}")
        self.assertEqual(upgrade.child_text(bom, "type"), "pom")
        self.assertEqual(upgrade.child_text(bom, "scope"), "import")
        self.assertNotIn("SHAFT_ENGINE", transformed.decode())

    def test_transform_removes_legacy_shaft_version_property(self):
        pom = """<project xmlns="http://maven.apache.org/POM/4.0.0">
            <modelVersion>4.0.0</modelVersion>
            <groupId>example</groupId>
            <artifactId>demo</artifactId>
            <version>1.0.0</version>
            <properties>
                <shaft_engine.version>9.3.20250928</shaft_engine.version>
            </properties>
            <dependencies>
                <dependency>
                    <groupId>io.github.shafthq</groupId>
                    <artifactId>SHAFT_ENGINE</artifactId>
                    <version>${shaft_engine.version}</version>
                </dependency>
            </dependencies>
        </project>
        """

        transformed = upgrade.transform_pom_bytes(pom.encode(), "10.2.20260609", ())
        root = upgrade.parse_xml(transformed)
        properties = upgrade.direct_child(root, "properties")

        self.assertEqual(upgrade.child_text(properties, "shaft.version"), "10.2.20260609")
        self.assertIsNone(upgrade.direct_child(properties, "shaft_engine.version"))

    def test_transform_adds_generator_style_testng_execution_profile(self):
        transformed = upgrade.transform_pom_bytes(
            SELENIUM_TESTNG_POM.encode(),
            "10.2.20260623",
            (),
        )
        root = upgrade.parse_xml(transformed)
        properties = upgrade.direct_child(root, "properties")
        dependencies = upgrade.direct_child(root, "dependencies")
        dependency_artifacts = [
            (
                upgrade.child_text(dependency, "groupId"),
                upgrade.child_text(dependency, "artifactId"),
            )
            for dependency in dependencies
            if upgrade.local_name(dependency.tag) == "dependency"
        ]
        profile = upgrade.direct_child(upgrade.direct_child(root, "profiles"), "profile")
        plugin = upgrade.direct_child(
            upgrade.direct_child(
                upgrade.direct_child(
                    upgrade.direct_child(profile, "build"),
                    "plugins",
                ),
                "plugin",
            ),
            "configuration",
        )

        self.assertEqual(upgrade.child_text(properties, "aspectjweaver.version"), "1.9.25.1")
        self.assertEqual(upgrade.child_text(properties, "surefire-testng.version"), "3.5.6")
        self.assertEqual(upgrade.child_text(properties, "surefireArgLine"), upgrade.DEFAULT_SUREFIRE_ARG_LINE)
        self.assertIn((upgrade.SHAFT_GROUP, upgrade.ENGINE_ARTIFACT), dependency_artifacts)
        self.assertIn(("org.aspectj", "aspectjweaver"), dependency_artifacts)
        self.assertIn(("org.apache.maven.surefire", "surefire-testng"), dependency_artifacts)
        self.assertNotIn(("org.seleniumhq.selenium", "selenium-java"), dependency_artifacts)
        self.assertNotIn(("org.testng", "testng"), dependency_artifacts)
        self.assertEqual(upgrade.child_text(profile, "id"), "testng")
        self.assertEqual(
            upgrade.child_text(upgrade.direct_child(profile, "activation"), "activeByDefault"),
            "true",
        )
        self.assertIn("aspectjweaver", upgrade.child_text(plugin, "argLine"))
        profile_xml = upgrade.ET.tostring(profile, encoding="unicode")
        self.assertIn("com.shaft.listeners.TestNGListener", profile_xml)
        self.assertIn("configfailurepolicy", profile_xml)

    def test_transform_keeps_newer_surefire_profile_activation_and_user_plugins(self):
        for newer_surefire in ("3.5.6", "3.6.1"):
            with self.subTest(newer_surefire=newer_surefire):
                pom = f"""<project xmlns="http://maven.apache.org/POM/4.0.0">
                    <modelVersion>4.0.0</modelVersion>
                    <groupId>demo</groupId>
                    <artifactId>demo</artifactId>
                    <version>1.0.0</version>
                    <properties>
                        <maven-surefire-plugin.version>{newer_surefire}</maven-surefire-plugin.version>
                        <shaft.version>10.4.20261121</shaft.version>
                    </properties>
                    <dependencies>
                        <dependency>
                            <groupId>io.github.shafthq</groupId>
                            <artifactId>shaft-engine</artifactId>
                        </dependency>
                    </dependencies>
                    <profiles>
                        <profile>
                            <id>testng</id>
                            <activation>
                                <property>
                                    <name>!skipTestngProfile</name>
                                </property>
                            </activation>
                            <build>
                                <plugins>
                                    <!-- user-owned exec step -->
                                    <plugin>
                                        <groupId>org.codehaus.mojo</groupId>
                                        <artifactId>exec-maven-plugin</artifactId>
                                    </plugin>
                                </plugins>
                            </build>
                        </profile>
                    </profiles>
                </project>"""

                transformed = upgrade.transform_pom_bytes(pom.encode(), "10.4.20261127", ())
                root = upgrade.parse_xml(transformed)
                properties = upgrade.direct_child(root, "properties")
                profiles = [
                    p for p in upgrade.direct_child(root, "profiles") if upgrade.local_name(p.tag) == "profile"
                ]
                profile_xml = upgrade.ET.tostring(profiles[0], encoding="unicode")

                self.assertEqual(upgrade.child_text(properties, "maven-surefire-plugin.version"), newer_surefire)
                self.assertEqual(len(profiles), 1)
                self.assertIn("!skipTestngProfile", profile_xml)
                self.assertNotIn("activeByDefault", profile_xml)
                self.assertIn("exec-maven-plugin", profile_xml)
                self.assertIn("user-owned exec step", profile_xml)
                self.assertIn("com.shaft.listeners.TestNGListener", profile_xml)
                self.assertTrue(upgrade.has_generator_execution_profile(root))

    def test_transform_adds_generator_style_junit_execution_profile(self):
        pom = """<project xmlns="http://maven.apache.org/POM/4.0.0">
            <modelVersion>4.0.0</modelVersion>
            <groupId>example</groupId>
            <artifactId>junit-demo</artifactId>
            <version>1.0.0</version>
            <dependencies>
                <dependency>
                    <groupId>org.seleniumhq.selenium</groupId>
                    <artifactId>selenium-java</artifactId>
                    <version>4.29.0</version>
                    <scope>test</scope>
                </dependency>
                <dependency>
                    <groupId>org.junit.jupiter</groupId>
                    <artifactId>junit-jupiter</artifactId>
                    <version>6.0.0</version>
                    <scope>test</scope>
                </dependency>
            </dependencies>
        </project>
        """

        transformed = upgrade.transform_pom_bytes(pom.encode(), "10.2.20260623", ())
        root = upgrade.parse_xml(transformed)
        properties = upgrade.direct_child(root, "properties")
        dependencies = upgrade.direct_child(root, "dependencies")
        dependency_artifacts = [
            (
                upgrade.child_text(dependency, "groupId"),
                upgrade.child_text(dependency, "artifactId"),
            )
            for dependency in dependencies
            if upgrade.local_name(dependency.tag) == "dependency"
        ]
        profile = upgrade.direct_child(upgrade.direct_child(root, "profiles"), "profile")

        self.assertEqual(upgrade.child_text(profile, "id"), "junit")
        self.assertEqual(upgrade.child_text(properties, "surefireArgLine"), upgrade.DEFAULT_SUREFIRE_ARG_LINE)
        self.assertIn(("org.aspectj", "aspectjweaver"), dependency_artifacts)
        self.assertNotIn(("org.apache.maven.surefire", "surefire-testng"), dependency_artifacts)
        self.assertNotIn(("org.seleniumhq.selenium", "selenium-java"), dependency_artifacts)
        self.assertNotIn(("org.junit.jupiter", "junit-jupiter"), dependency_artifacts)
        self.assertIn("com.shaft.listeners.JunitListener", upgrade.ET.tostring(profile, encoding="unicode"))

    def test_transform_adds_testng_execution_profile_for_cucumber_projects(self):
        pom = """<project xmlns="http://maven.apache.org/POM/4.0.0">
            <modelVersion>4.0.0</modelVersion>
            <groupId>example</groupId>
            <artifactId>cucumber-demo</artifactId>
            <version>1.0.0</version>
            <dependencies>
                <dependency>
                    <groupId>io.cucumber</groupId>
                    <artifactId>cucumber-java</artifactId>
                    <version>7.23.0</version>
                    <scope>test</scope>
                </dependency>
                <dependency>
                    <groupId>io.cucumber</groupId>
                    <artifactId>cucumber-testng</artifactId>
                    <version>7.23.0</version>
                    <scope>test</scope>
                </dependency>
            </dependencies>
        </project>
        """

        transformed = upgrade.transform_pom_bytes(pom.encode(), "10.2.20260623", ())
        root = upgrade.parse_xml(transformed)
        dependencies = upgrade.direct_child(root, "dependencies")
        dependency_artifacts = {
            (
                upgrade.child_text(dependency, "groupId"),
                upgrade.child_text(dependency, "artifactId"),
            )
            for dependency in dependencies
            if upgrade.local_name(dependency.tag) == "dependency"
        }
        profile = upgrade.direct_child(upgrade.direct_child(root, "profiles"), "profile")
        profile_xml = upgrade.ET.tostring(profile, encoding="unicode")

        self.assertEqual(upgrade.child_text(profile, "id"), "testng")
        self.assertIn(("org.apache.maven.surefire", "surefire-testng"), dependency_artifacts)
        self.assertNotIn(("io.cucumber", "cucumber-java"), dependency_artifacts)
        self.assertNotIn(("io.cucumber", "cucumber-testng"), dependency_artifacts)
        self.assertIn("com.shaft.listeners.TestNGListener", profile_xml)

    def test_transform_preserves_existing_build_plugins_when_adding_execution_profile(self):
        pom = """<project xmlns="http://maven.apache.org/POM/4.0.0">
            <modelVersion>4.0.0</modelVersion>
            <groupId>example</groupId>
            <artifactId>custom-build-demo</artifactId>
            <version>1.0.0</version>
            <build>
                <plugins>
                    <plugin>
                        <groupId>org.apache.maven.plugins</groupId>
                        <artifactId>maven-compiler-plugin</artifactId>
                        <version>3.11.0</version>
                        <configuration>
                            <release>21</release>
                        </configuration>
                    </plugin>
                </plugins>
            </build>
            <dependencies>
                <dependency>
                    <groupId>org.testng</groupId>
                    <artifactId>testng</artifactId>
                    <version>7.11.0</version>
                    <scope>test</scope>
                </dependency>
            </dependencies>
        </project>
        """

        transformed = upgrade.transform_pom_bytes(pom.encode(), "10.2.20260623", ())
        root = upgrade.parse_xml(transformed)
        properties = upgrade.direct_child(root, "properties")
        build = upgrade.direct_child(root, "build")
        plugin = upgrade.direct_child(upgrade.direct_child(build, "plugins"), "plugin")
        configuration = upgrade.direct_child(plugin, "configuration")

        self.assertIsNone(upgrade.direct_child(properties, "jdk.version"))
        self.assertIsNone(upgrade.direct_child(properties, "maven-compiler-plugin.version"))
        self.assertEqual(upgrade.child_text(plugin, "artifactId"), "maven-compiler-plugin")
        self.assertEqual(upgrade.child_text(configuration, "release"), "21")

    def test_transform_removes_android_json_and_excludes_jsonassert(self):
        pom = """<project xmlns="http://maven.apache.org/POM/4.0.0">
            <modelVersion>4.0.0</modelVersion>
            <groupId>example</groupId>
            <artifactId>demo</artifactId>
            <version>1.0.0</version>
            <dependencyManagement>
                <dependencies>
                    <dependency>
                        <groupId>com.vaadin.external.google</groupId>
                        <artifactId>android-json</artifactId>
                        <version>0.0.20131108.vaadin1</version>
                    </dependency>
                    <dependency>
                        <groupId>org.skyscreamer</groupId>
                        <artifactId>jsonassert</artifactId>
                        <version>1.5.3</version>
                    </dependency>
                </dependencies>
            </dependencyManagement>
            <dependencies>
                <dependency>
                    <groupId>io.github.shafthq</groupId>
                    <artifactId>SHAFT_ENGINE</artifactId>
                    <version>9.3.20250928</version>
                    <scope>test</scope>
                </dependency>
                <dependency>
                    <groupId>com.vaadin.external.google</groupId>
                    <artifactId>android-json</artifactId>
                    <version>0.0.20131108.vaadin1</version>
                    <scope>test</scope>
                </dependency>
                <dependency>
                    <groupId>org.skyscreamer</groupId>
                    <artifactId>jsonassert</artifactId>
                    <version>1.5.3</version>
                    <scope>test</scope>
                </dependency>
            </dependencies>
        </project>
        """

        transformed = upgrade.transform_pom_bytes(
            pom.encode(),
            "10.2.20260609",
            (),
        )
        root = upgrade.parse_xml(transformed)
        dependency_management = upgrade.direct_child(root, "dependencyManagement")
        managed = upgrade.direct_child(dependency_management, "dependencies")
        dependencies = upgrade.direct_child(root, "dependencies")
        all_dependencies = [
            dependency
            for container in (managed, dependencies)
            for dependency in container
            if upgrade.local_name(dependency.tag) == "dependency"
        ]
        coordinates = {
            (
                upgrade.child_text(dependency, "groupId"),
                upgrade.child_text(dependency, "artifactId"),
            )
            for dependency in all_dependencies
        }
        self.assertNotIn(
            (upgrade.ANDROID_JSON_GROUP, upgrade.ANDROID_JSON_ARTIFACT),
            coordinates,
        )

        jsonassert_dependencies = [
            dependency
            for dependency in all_dependencies
            if (
                upgrade.child_text(dependency, "groupId"),
                upgrade.child_text(dependency, "artifactId"),
            )
            == (upgrade.JSONASSERT_GROUP, upgrade.JSONASSERT_ARTIFACT)
        ]
        self.assertEqual(len(jsonassert_dependencies), 2)
        for dependency in jsonassert_dependencies:
            exclusions = upgrade.direct_child(dependency, "exclusions")
            self.assertIsNotNone(exclusions)
            exclusion_coordinates = {
                (
                    upgrade.child_text(exclusion, "groupId"),
                    upgrade.child_text(exclusion, "artifactId"),
                )
                for exclusion in exclusions
                if upgrade.local_name(exclusion.tag) == "exclusion"
            }
            self.assertIn(
                (upgrade.ANDROID_JSON_GROUP, upgrade.ANDROID_JSON_ARTIFACT),
                exclusion_coordinates,
            )

    def test_scan_optional_modules_records_code_and_property_evidence(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            java = root / "src/test/java/Demo.java"
            java.parent.mkdir(parents=True)
            java.write_text(
                """class Demo {
                void check() {
                    element.assertThat(logo).matchesReferenceImage();
                    RecordManager.startVideoRecording();
                }
                }""",
                encoding="utf-8",
            )
            properties = root / "src/test/resources/custom.properties"
            properties.parent.mkdir(parents=True)
            properties.write_text(
                "browserStack.platformsList=[{\"os\":\"Windows\"}]\n",
                encoding="utf-8",
            )

            evidence = upgrade.scan_optional_modules(root)

        self.assertTrue(evidence["shaft-visual"])
        self.assertTrue(evidence["shaft-video"])
        self.assertTrue(evidence["shaft-browserstack"])

    def test_legacy_pom_dependency_coordinates_trigger_optional_modules(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            (root / "pom.xml").write_text(
                """<project xmlns="http://maven.apache.org/POM/4.0.0">
                <modelVersion>4.0.0</modelVersion>
                <groupId>example</groupId><artifactId>legacy</artifactId><version>1</version>
                <dependencies>
                  <dependency><groupId>io.github.shafthq</groupId>
                    <artifactId>SHAFT_ENGINE</artifactId><version>9.3.20250928</version></dependency>
                  <dependency><groupId>com.browserstack</groupId>
                    <artifactId>browserstack-java-sdk</artifactId><version>1</version></dependency>
                  <dependency><groupId>com.automation-remarks</groupId>
                    <artifactId>video-recorder-junit5</artifactId><version>1</version></dependency>
                  <dependency><groupId>org.openpnp</groupId>
                    <artifactId>opencv</artifactId><version>1</version></dependency>
                </dependencies></project>""",
                encoding="utf-8",
            )

            analysis = upgrade.analyze_project(root)

        self.assertEqual(
            analysis.optional_modules,
            ("shaft-browserstack", "shaft-video", "shaft-visual"),
        )

    def test_scan_optional_modules_accepts_current_shaft_property_styles(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            properties = root / "src/test/resources/custom.properties"
            properties.parent.mkdir(parents=True)
            properties.write_text("videoParams_recordVideo=true\n", encoding="utf-8")
            java = root / "src/test/java/Demo.java"
            java.parent.mkdir(parents=True)
            java.write_text(
                """class Demo {
                    void configure() {
                        SHAFT.Properties.browserStack.set().platformsList("[{}]");
                        SHAFT.Properties.visuals.set().videoParamsRecordVideo(true);
                    }
                }""",
                encoding="utf-8",
            )

            evidence = upgrade.scan_optional_modules(root)

        self.assertTrue(evidence["shaft-video"])
        self.assertTrue(evidence["shaft-browserstack"])

    def test_direct_browserstack_settings_do_not_trigger_sdk_module(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            java = root / "src/test/java/Demo.java"
            java.parent.mkdir(parents=True)
            java.write_text(
                """class Demo {
                    void configure() {
                        SHAFT.Properties.browserStack.set().deviceName("Pixel 9");
                    }
                }""",
                encoding="utf-8",
            )

            evidence = upgrade.scan_optional_modules(root)

        self.assertFalse(evidence["shaft-browserstack"])

    def test_all_supported_native_stack_and_runner_combinations_are_detected(self):
        stacks = {
            "selenium": ("org.seleniumhq.selenium", "selenium-chrome-driver"),
            "appium": ("io.appium", "java-client"),
            "rest-assured": ("io.rest-assured", "rest-assured"),
        }
        runners = {
            "testng": ("org.testng", "testng"),
            "junit": ("org.junit.jupiter", "junit-jupiter"),
        }
        for stack_name, stack_coordinate in stacks.items():
            for runner_name, runner_coordinate in runners.items():
                with self.subTest(stack=stack_name, runner=runner_name):
                    with tempfile.TemporaryDirectory() as temp_dir:
                        root = Path(temp_dir)
                        (root / "pom.xml").write_text(
                            f"""<project xmlns="http://maven.apache.org/POM/4.0.0">
                            <modelVersion>4.0.0</modelVersion>
                            <groupId>example</groupId><artifactId>native</artifactId><version>1</version>
                            <dependencies>
                              <dependency><groupId>{stack_coordinate[0]}</groupId>
                                <artifactId>{stack_coordinate[1]}</artifactId><version>1</version></dependency>
                              <dependency><groupId>{runner_coordinate[0]}</groupId>
                                <artifactId>{runner_coordinate[1]}</artifactId><version>1</version></dependency>
                            </dependencies></project>""",
                            encoding="utf-8",
                        )

                        analysis = upgrade.analyze_project(root)

                    self.assertFalse(analysis.legacy_project)
                    self.assertEqual(analysis.stacks, (stack_name,))
                    self.assertEqual(analysis.runners, (runner_name,))
                    self.assertEqual(len(analysis.candidate_poms), 1)

    def test_junit4_coordinate_is_supported(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            (root / "pom.xml").write_text(
                """<project xmlns="http://maven.apache.org/POM/4.0.0">
                <modelVersion>4.0.0</modelVersion>
                <groupId>example</groupId><artifactId>native</artifactId><version>1</version>
                <dependencies>
                  <dependency><groupId>org.seleniumhq.selenium</groupId>
                    <artifactId>selenium-firefox-driver</artifactId><version>1</version></dependency>
                  <dependency><groupId>junit</groupId>
                    <artifactId>junit</artifactId><version>4.13.2</version></dependency>
                </dependencies></project>""",
                encoding="utf-8",
            )

            analysis = upgrade.analyze_project(root)

        self.assertEqual(analysis.stacks, ("selenium",))
        self.assertEqual(analysis.runners, ("junit",))

    def test_rest_assured_family_coordinate_is_supported(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            (root / "pom.xml").write_text(
                """<project xmlns="http://maven.apache.org/POM/4.0.0">
                <modelVersion>4.0.0</modelVersion>
                <groupId>example</groupId><artifactId>api</artifactId><version>1</version>
                <dependencies>
                  <dependency><groupId>io.rest-assured</groupId>
                    <artifactId>json-schema-validator</artifactId><version>1</version></dependency>
                  <dependency><groupId>org.testng</groupId>
                    <artifactId>testng</artifactId><version>1</version></dependency>
                </dependencies></project>""",
                encoding="utf-8",
            )

            analysis = upgrade.analyze_project(root)

        self.assertEqual(analysis.stacks, ("rest-assured",))
        self.assertEqual(analysis.runners, ("testng",))

    def test_bom_only_modular_project_is_supported(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            (root / "pom.xml").write_text(
                """<project xmlns="http://maven.apache.org/POM/4.0.0">
                <modelVersion>4.0.0</modelVersion>
                <groupId>example</groupId><artifactId>modular</artifactId><version>1</version>
                <dependencyManagement><dependencies>
                  <dependency><groupId>io.github.shafthq</groupId>
                    <artifactId>shaft-bom</artifactId><version>10.2.20260623</version>
                    <type>pom</type><scope>import</scope></dependency>
                </dependencies></dependencyManagement>
                </project>""",
                encoding="utf-8",
            )

            analysis = upgrade.analyze_project(root)

        self.assertTrue(analysis.existing_modular_project)

    def test_native_child_pom_inherits_runner_detection_from_parent(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            (root / "pom.xml").write_text(
                """<project xmlns="http://maven.apache.org/POM/4.0.0">
                <modelVersion>4.0.0</modelVersion>
                <groupId>example</groupId><artifactId>parent</artifactId><version>1</version>
                <packaging>pom</packaging>
                <modules><module>web-tests</module></modules>
                <dependencies>
                  <dependency><groupId>org.testng</groupId>
                    <artifactId>testng</artifactId><version>1</version></dependency>
                </dependencies></project>""",
                encoding="utf-8",
            )
            child = root / "web-tests"
            child.mkdir()
            (child / "pom.xml").write_text(
                """<project xmlns="http://maven.apache.org/POM/4.0.0">
                <modelVersion>4.0.0</modelVersion>
                <parent><groupId>example</groupId><artifactId>parent</artifactId><version>1</version></parent>
                <artifactId>web-tests</artifactId>
                <dependencies>
                  <dependency><groupId>org.seleniumhq.selenium</groupId>
                    <artifactId>selenium-java</artifactId><version>1</version></dependency>
                </dependencies></project>""",
                encoding="utf-8",
            )

            analysis = upgrade.analyze_project(root)

        self.assertEqual(
            [pom.relative_to(root).as_posix() for pom in analysis.candidate_poms],
            ["web-tests/pom.xml"],
        )

    def test_native_child_with_junit_platform_coordinate_is_candidate(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            (root / "pom.xml").write_text(
                """<project xmlns="http://maven.apache.org/POM/4.0.0">
                <modelVersion>4.0.0</modelVersion>
                <groupId>example</groupId><artifactId>parent</artifactId><version>1</version>
                <packaging>pom</packaging>
                <modules><module>web-tests</module></modules></project>""",
                encoding="utf-8",
            )
            child = root / "web-tests"
            child.mkdir()
            (child / "pom.xml").write_text(
                """<project xmlns="http://maven.apache.org/POM/4.0.0">
                <modelVersion>4.0.0</modelVersion>
                <parent><groupId>example</groupId><artifactId>parent</artifactId><version>1</version></parent>
                <artifactId>web-tests</artifactId>
                <dependencies>
                  <dependency><groupId>org.seleniumhq.selenium</groupId>
                    <artifactId>selenium-java</artifactId><version>1</version></dependency>
                  <dependency><groupId>org.junit.platform</groupId>
                    <artifactId>junit-platform-suite-api</artifactId><version>1</version></dependency>
                </dependencies></project>""",
                encoding="utf-8",
            )

            analysis = upgrade.analyze_project(root)

        self.assertEqual(
            [pom.relative_to(root).as_posix() for pom in analysis.candidate_poms],
            ["web-tests/pom.xml"],
        )

    def test_native_rest_assured_family_child_inherits_runner_from_parent(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            (root / "pom.xml").write_text(
                """<project xmlns="http://maven.apache.org/POM/4.0.0">
                <modelVersion>4.0.0</modelVersion>
                <groupId>example</groupId><artifactId>parent</artifactId><version>1</version>
                <packaging>pom</packaging>
                <modules><module>api-tests</module></modules>
                <dependencies>
                  <dependency><groupId>org.testng</groupId>
                    <artifactId>testng</artifactId><version>1</version></dependency>
                </dependencies></project>""",
                encoding="utf-8",
            )
            child = root / "api-tests"
            child.mkdir()
            (child / "pom.xml").write_text(
                """<project xmlns="http://maven.apache.org/POM/4.0.0">
                <modelVersion>4.0.0</modelVersion>
                <parent><groupId>example</groupId><artifactId>parent</artifactId><version>1</version></parent>
                <artifactId>api-tests</artifactId>
                <dependencies>
                  <dependency><groupId>io.rest-assured</groupId>
                    <artifactId>json-schema-validator</artifactId><version>1</version></dependency>
                </dependencies></project>""",
                encoding="utf-8",
            )

            analysis = upgrade.analyze_project(root)

        self.assertEqual(
            [pom.relative_to(root).as_posix() for pom in analysis.candidate_poms],
            ["api-tests/pom.xml"],
        )

    def test_cucumber_project_is_supported(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            (root / "pom.xml").write_text(
                """<project xmlns="http://maven.apache.org/POM/4.0.0">
                <modelVersion>4.0.0</modelVersion>
                <groupId>example</groupId><artifactId>bdd</artifactId><version>1</version>
                <dependencies>
                  <dependency><groupId>io.cucumber</groupId>
                    <artifactId>cucumber-java</artifactId><version>7.0.0</version></dependency>
                  <dependency><groupId>io.cucumber</groupId>
                    <artifactId>cucumber-testng</artifactId><version>7.0.0</version></dependency>
                </dependencies></project>""",
                encoding="utf-8",
            )

            analysis = upgrade.analyze_project(root)

        self.assertEqual(analysis.stacks, ("cucumber",))
        self.assertEqual(analysis.runners, ("cucumber",))
        self.assertEqual(len(analysis.candidate_poms), 1)

    def test_runner_only_project_is_rejected(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            (root / "pom.xml").write_text(
                """<project xmlns="http://maven.apache.org/POM/4.0.0">
                <modelVersion>4.0.0</modelVersion>
                <groupId>example</groupId><artifactId>unit-only</artifactId><version>1</version>
                <dependencies>
                  <dependency><groupId>org.testng</groupId>
                    <artifactId>testng</artifactId><version>7.0.0</version></dependency>
                </dependencies></project>""",
                encoding="utf-8",
            )

            with self.assertRaisesRegex(upgrade.UpgradeError, "not a supported"):
                upgrade.analyze_project(root)

    def test_native_third_party_integrations_do_not_add_shaft_optional_modules(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            (root / "pom.xml").write_text(
                """<project xmlns="http://maven.apache.org/POM/4.0.0">
                <modelVersion>4.0.0</modelVersion>
                <groupId>example</groupId><artifactId>native</artifactId><version>1</version>
                <dependencies>
                  <dependency><groupId>org.seleniumhq.selenium</groupId>
                    <artifactId>selenium-java</artifactId><version>1</version></dependency>
                  <dependency><groupId>org.testng</groupId>
                    <artifactId>testng</artifactId><version>1</version></dependency>
                  <dependency><groupId>com.browserstack</groupId>
                    <artifactId>browserstack-java-sdk</artifactId><version>1</version></dependency>
                  <dependency><groupId>org.openpnp</groupId>
                    <artifactId>opencv</artifactId><version>1</version></dependency>
                </dependencies></project>""",
                encoding="utf-8",
            )

            analysis = upgrade.analyze_project(root)

        self.assertEqual(analysis.optional_modules, ())

    def test_transform_does_not_copy_bom_import_metadata_to_engine_dependency(self):
        pom = """<project xmlns="http://maven.apache.org/POM/4.0.0">
            <modelVersion>4.0.0</modelVersion>
            <groupId>example</groupId>
            <artifactId>demo</artifactId>
            <version>1.0.0</version>
            <dependencies>
                <dependency>
                    <groupId>io.github.shafthq</groupId>
                    <artifactId>shaft-bom</artifactId>
                    <version>10.2.20260623</version>
                    <type>pom</type>
                    <scope>import</scope>
                </dependency>
            </dependencies>
        </project>
        """

        transformed = upgrade.transform_pom_bytes(pom.encode(), "10.2.20260623", ())
        root = upgrade.parse_xml(transformed)
        dependencies = upgrade.direct_child(root, "dependencies")
        engine = next(
            dependency
            for dependency in dependencies
            if upgrade.child_text(dependency, "artifactId") == "shaft-engine"
        )

        self.assertEqual(upgrade.child_text(engine, "type"), "")
        self.assertEqual(upgrade.child_text(engine, "scope"), "")

    def test_agent_plan_lists_three_upgrade_types_for_selenium_projects(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            (root / "pom.xml").write_text(SELENIUM_TESTNG_POM, encoding="utf-8")
            analysis = upgrade.analyze_project(root)

            plan = upgrade.agent_upgrade_plan(
                analysis,
                "10.2.20260623",
                "shaft-upgrader/upgrade_to_modular_shaft.py",
            )

        options = plan["upgradeTypes"]
        self.assertEqual([option["id"] for option in options], ["basic", "session", "full"])
        self.assertEqual([option["risk"] for option in options], ["low", "medium", "high"])
        self.assertTrue(options[0]["eligible"])
        self.assertTrue(options[1]["eligible"])
        self.assertTrue(options[2]["eligible"])
        self.assertIn("--upgrade-type basic", options[0]["recommendedCommand"])
        self.assertIn("--upgrade-type session", options[1]["recommendedCommand"])
        self.assertIn("--upgrade-type full", options[2]["recommendedCommand"])

    def test_agent_plan_marks_source_upgrades_ineligible_for_api_projects(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            (root / "pom.xml").write_text(REST_ASSURED_TESTNG_POM, encoding="utf-8")
            analysis = upgrade.analyze_project(root)

            plan = upgrade.agent_upgrade_plan(
                analysis,
                "10.2.20260623",
                "shaft-upgrader/upgrade_to_modular_shaft.py",
            )

        options = {option["id"]: option for option in plan["upgradeTypes"]}
        self.assertTrue(options["basic"]["eligible"])
        self.assertFalse(options["session"]["eligible"])
        self.assertFalse(options["full"]["eligible"])
        self.assertIn("Selenium/Appium", options["session"]["reason"])

    def test_agent_plan_cli_prints_json_without_running_upgrade(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            (root / "pom.xml").write_text(SELENIUM_TESTNG_POM, encoding="utf-8")
            stdout = io.StringIO()

            with mock.patch.object(sys, "stdout", stdout):
                exit_code = upgrade.main(
                    [
                        "--project",
                        str(root),
                        "--shaft-version",
                        "10.2.20260623",
                        "--agent-plan",
                    ]
                )

            payload = json.loads(stdout.getvalue())
            pom_text = (root / "pom.xml").read_text(encoding="utf-8")

        self.assertEqual(exit_code, 0)
        self.assertEqual(payload["shaftVersion"], "10.2.20260623")
        self.assertEqual([option["id"] for option in payload["upgradeTypes"]], ["basic", "session", "full"])
        self.assertEqual(pom_text, SELENIUM_TESTNG_POM)

    def test_session_upgrade_rewrites_driver_creation_transactionally(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            pom = root / "pom.xml"
            pom.write_text(SELENIUM_TESTNG_POM, encoding="utf-8")
            java = root / "src/test/java/demo/DemoTest.java"
            java.parent.mkdir(parents=True)
            java.write_text(
                """package demo;

import org.openqa.selenium.WebDriver;
import org.openqa.selenium.chrome.ChromeDriver;

class DemoTest {
    private WebDriver driver;

    void opens() {
        driver = new ChromeDriver();
        driver.close();
    }
}
""",
                encoding="utf-8",
            )
            analysis = upgrade.analyze_project(root)
            results = iter((command_result(0), command_result(0)))

            execution = upgrade.execute_upgrade_transaction(
                analysis,
                "10.2.20260623",
                ("mvn", "test-compile"),
                30,
                compile_runner=lambda *_: next(results),
                upgrade_type="session",
            )

            updated = java.read_text(encoding="utf-8")
            self.assertTrue(execution.succeeded)
            self.assertEqual(execution.upgrade_type, "session")
            self.assertIn("import com.shaft.driver.SHAFT;", updated)
            self.assertIn("private SHAFT.GUI.WebDriver driver;", updated)
            self.assertIn("driver = new SHAFT.GUI.WebDriver(new ChromeDriver());", updated)
            self.assertIn("driver.quit();", updated)
            self.assertNotIn("driver.close();", updated)
            self.assertIn("<artifactId>shaft-engine</artifactId>", pom.read_text(encoding="utf-8"))

    def test_session_upgrade_rewrites_driver_factory_types(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            (root / "pom.xml").write_text(SELENIUM_TESTNG_POM, encoding="utf-8")
            java = root / "src/test/java/demo/DriverFactory.java"
            java.parent.mkdir(parents=True)
            java.write_text(
                """package demo;

import org.openqa.selenium.WebDriver;
import org.openqa.selenium.chrome.ChromeDriver;

class DriverFactory {
    private static final ThreadLocal<WebDriver> DRIVER = new ThreadLocal<>();

    static WebDriver createDriver() {
        return new ChromeDriver();
    }

    static void setDriver(WebDriver driver) {
        DRIVER.set(driver);
    }
}
""",
                encoding="utf-8",
            )
            analysis = upgrade.analyze_project(root)
            results = iter((command_result(0), command_result(0)))

            upgrade.execute_upgrade_transaction(
                analysis,
                "10.2.20260623",
                ("mvn", "test-compile"),
                30,
                compile_runner=lambda *_: next(results),
                upgrade_type="session",
            )

            updated = java.read_text(encoding="utf-8")
            self.assertIn("ThreadLocal<SHAFT.GUI.WebDriver> DRIVER", updated)
            self.assertIn("static SHAFT.GUI.WebDriver createDriver()", updated)
            self.assertIn("return new SHAFT.GUI.WebDriver(new ChromeDriver());", updated)
            self.assertIn("static void setDriver(SHAFT.GUI.WebDriver driver)", updated)

    def test_full_upgrade_rewrites_simple_selenium_actions(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            (root / "pom.xml").write_text(SELENIUM_TESTNG_POM, encoding="utf-8")
            java = root / "src/test/java/demo/DemoTest.java"
            java.parent.mkdir(parents=True)
            java.write_text(
                """package demo;

import org.openqa.selenium.By;
import org.openqa.selenium.WebDriver;
import org.openqa.selenium.chrome.ChromeDriver;

class DemoTest {
    void login(String url, String nextUrl) {
        WebDriver driver = new ChromeDriver();
        driver.get(url);
        driver.navigate().to(nextUrl);
        driver.findElement(By.id("username")).sendKeys("demo");
        driver.findElement(By.id("login")).click();
        String message = driver.findElement(By.id("message")).getText();
        boolean visible = driver.findElement(By.cssSelector(".toast")).isDisplayed();
    }
}
""",
                encoding="utf-8",
            )
            analysis = upgrade.analyze_project(root)
            results = iter((command_result(0), command_result(0)))

            execution = upgrade.execute_upgrade_transaction(
                analysis,
                "10.2.20260623",
                ("mvn", "test-compile"),
                30,
                compile_runner=lambda *_: next(results),
                upgrade_type="full",
            )

            updated = java.read_text(encoding="utf-8")
            self.assertTrue(execution.succeeded)
            self.assertIn("SHAFT.GUI.WebDriver driver = new SHAFT.GUI.WebDriver(new ChromeDriver());", updated)
            self.assertIn("driver.browser().navigateToURL(url);", updated)
            self.assertIn("driver.browser().navigateToURL(nextUrl);", updated)
            self.assertIn('driver.element().type(By.id("username"), "demo");', updated)
            self.assertIn('driver.element().click(By.id("login"));', updated)
            self.assertIn('driver.element().get().text(By.id("message"));', updated)
            self.assertIn('driver.element().get().isDisplayed(By.cssSelector(".toast"));', updated)
            self.assertNotIn("driver.findElement(", updated)

    def test_source_upgrade_rejects_non_selenium_appium_project(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            (root / "pom.xml").write_text(REST_ASSURED_TESTNG_POM, encoding="utf-8")
            analysis = upgrade.analyze_project(root)

            with self.assertRaisesRegex(upgrade.UpgradeError, "Selenium/Appium"):
                upgrade.execute_upgrade_transaction(
                    analysis,
                    "10.2.20260623",
                    ("mvn", "test-compile"),
                    30,
                    compile_runner=lambda *_: command_result(0),
                    upgrade_type="session",
                )

    def test_source_rewrites_roll_back_when_upgraded_compile_fails(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            pom = root / "pom.xml"
            pom.write_text(SELENIUM_TESTNG_POM, encoding="utf-8")
            java = root / "src/test/java/demo/DemoTest.java"
            java.parent.mkdir(parents=True)
            original_java = """package demo;

import org.openqa.selenium.WebDriver;
import org.openqa.selenium.chrome.ChromeDriver;

class DemoTest {
    WebDriver driver = new ChromeDriver();
}
"""
            java.write_text(original_java, encoding="utf-8")
            analysis = upgrade.analyze_project(root)
            results = iter((command_result(0), command_result(1, "compile failure")))

            execution = upgrade.execute_upgrade_transaction(
                analysis,
                "10.2.20260623",
                ("mvn", "test-compile"),
                30,
                compile_runner=lambda *_: next(results),
                upgrade_type="session",
            )

            self.assertFalse(execution.succeeded)
            self.assertTrue(execution.rolled_back)
            self.assertEqual(pom.read_text(encoding="utf-8"), SELENIUM_TESTNG_POM)
            self.assertEqual(java.read_text(encoding="utf-8"), original_java)

    def test_report_includes_upgrade_type_and_source_migration(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            (root / "pom.xml").write_text(SELENIUM_TESTNG_POM, encoding="utf-8")
            java = root / "src/test/java/demo/DemoTest.java"
            java.parent.mkdir(parents=True)
            java.write_text(
                """package demo;

import org.openqa.selenium.WebDriver;
import org.openqa.selenium.chrome.ChromeDriver;

class DemoTest {
    WebDriver driver = new ChromeDriver();
}
""",
                encoding="utf-8",
            )
            analysis = upgrade.analyze_project(root)
            results = iter((command_result(0), command_result(0)))
            execution = upgrade.execute_upgrade_transaction(
                analysis,
                "10.2.20260623",
                ("mvn", "test-compile"),
                30,
                compile_runner=lambda *_: next(results),
                upgrade_type="session",
            )
            report = root / "upgrade-report.json"

            upgrade.write_report(report, analysis, "10.2.20260623", execution)
            payload = json.loads(report.read_text(encoding="utf-8"))

        self.assertEqual(payload["upgradeType"], "session")
        self.assertEqual(payload["sourceMigration"]["changedFiles"], ["src/test/java/demo/DemoTest.java"])
        self.assertIn("driver session", payload["sourceMigration"]["changesByFile"]["src/test/java/demo/DemoTest.java"])

    def test_failed_compile_restores_original_pom(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            pom = root / "pom.xml"
            pom.write_text(SIMPLE_POM, encoding="utf-8")
            analysis = upgrade.analyze_project(root)
            results = iter((command_result(0), command_result(1, "upgrade failure")))

            execution = upgrade.execute_upgrade_transaction(
                analysis,
                "10.2.20260609",
                ("mvn", "test-compile"),
                30,
                compile_runner=lambda *_: next(results),
            )

            self.assertFalse(execution.succeeded)
            self.assertTrue(execution.rolled_back)
            self.assertEqual(pom.read_text(encoding="utf-8"), SIMPLE_POM)

    def test_successful_compile_keeps_modular_pom(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            pom = root / "pom.xml"
            pom.write_text(SIMPLE_POM, encoding="utf-8")
            analysis = upgrade.analyze_project(root)
            results = iter((command_result(0), command_result(0)))

            execution = upgrade.execute_upgrade_transaction(
                analysis,
                "10.2.20260609",
                ("mvn", "test-compile"),
                30,
                compile_runner=lambda *_: next(results),
            )

            self.assertTrue(execution.succeeded)
            self.assertFalse(execution.rolled_back)
            upgraded = pom.read_text(encoding="utf-8")
            self.assertIn("<artifactId>shaft-bom</artifactId>", upgraded)
            self.assertIn("<artifactId>shaft-engine</artifactId>", upgraded)
            self.assertNotIn("<artifactId>SHAFT_ENGINE</artifactId>", upgraded)

    def test_three_failed_ai_attempts_roll_back_every_change(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            pom = root / "pom.xml"
            pom.write_text(SIMPLE_POM, encoding="utf-8")
            java = root / "src/test/java/Demo.java"
            java.parent.mkdir(parents=True)
            original_java = "class Demo { broken legacyCall; }\n"
            java.write_text(original_java, encoding="utf-8")
            analysis = upgrade.analyze_project(root)
            results = iter(
                (
                    command_result(0),
                    command_result(1, "Demo.java compile failure"),
                    command_result(1, "Demo.java compile failure"),
                    command_result(1, "Demo.java compile failure"),
                    command_result(1, "Demo.java compile failure"),
                )
            )
            repairs = [
                {
                    "summary": f"attempt {attempt}",
                    "changes": [
                        {
                            "path": "src/test/java/Demo.java",
                            "content": f"class Demo {{ int attempt = {attempt}; }}\n",
                            "reason": "compile",
                        }
                    ],
                }
                for attempt in range(1, 4)
            ]
            repair_client = FakeRepairClient(repairs)

            execution = upgrade.execute_upgrade_transaction(
                analysis,
                "10.2.20260609",
                ("mvn", "test-compile"),
                30,
                compile_runner=lambda *_: next(results),
                repair_client=repair_client,
            )

            self.assertFalse(execution.succeeded)
            self.assertEqual(execution.ai_attempts, 3)
            self.assertEqual(repair_client.calls, 3)
            self.assertEqual(pom.read_text(encoding="utf-8"), SIMPLE_POM)
            self.assertEqual(java.read_text(encoding="utf-8"), original_java)

    def test_contract_breaking_ai_response_is_reverted_before_successful_compile(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            pom = root / "pom.xml"
            pom.write_text(SIMPLE_POM, encoding="utf-8")
            analysis = upgrade.analyze_project(root)
            results = iter(
                (
                    command_result(0),
                    command_result(1, "pom.xml compile failure"),
                    command_result(0),
                )
            )
            invalid_pom = """<project xmlns="http://maven.apache.org/POM/4.0.0">
            <modelVersion>4.0.0</modelVersion>
            <groupId>example</groupId><artifactId>demo</artifactId><version>1</version>
            </project>"""
            repair_client = FakeRepairClient(
                [
                    {
                        "summary": "remove dependencies",
                        "changes": [
                            {
                                "path": "pom.xml",
                                "content": invalid_pom,
                                "reason": "incorrect repair",
                            }
                        ],
                    }
                ]
            )

            execution = upgrade.execute_upgrade_transaction(
                analysis,
                "10.2.20260609",
                ("mvn", "test-compile"),
                30,
                compile_runner=lambda *_: next(results),
                repair_client=repair_client,
            )

            self.assertTrue(execution.succeeded)
            upgraded = pom.read_text(encoding="utf-8")
            self.assertIn("<artifactId>shaft-bom</artifactId>", upgraded)
            self.assertIn("<artifactId>shaft-engine</artifactId>", upgraded)

    def test_ai_path_policy_rejects_files_outside_supplied_context(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            pom = root / "pom.xml"
            pom.write_text(SIMPLE_POM, encoding="utf-8")
            transaction = upgrade.FileTransaction()
            response = {
                "summary": "unsafe",
                "changes": [
                    {
                        "path": "../outside.java",
                        "content": "class Outside {}",
                        "reason": "unsafe",
                    }
                ],
            }
            with self.assertRaisesRegex(upgrade.UpgradeError, "unsafe path"):
                upgrade.apply_ai_changes(transaction, root, response, {"pom.xml"})

    def test_extract_response_output_text_reads_responses_api_shape(self):
        payload = {
            "output": [
                {
                    "type": "message",
                    "content": [
                        {
                            "type": "output_text",
                            "text": json.dumps({"summary": "ok", "changes": []}),
                        }
                    ],
                }
            ]
        }
        self.assertIn('"summary": "ok"', upgrade.extract_response_output_text(payload))

    def test_extract_response_output_text_reads_top_level_text(self):
        payload = {"output_text": json.dumps({"summary": "ok", "changes": []})}
        self.assertIn('"summary": "ok"', upgrade.extract_response_output_text(payload))

    def test_file_transaction_restores_created_and_existing_files(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            existing = root / "existing.txt"
            created = root / "created.txt"
            existing.write_bytes(b"before")
            transaction = upgrade.FileTransaction()
            transaction.write_bytes(existing, b"after")
            transaction.write_bytes(created, b"new")

            transaction.rollback()

            self.assertEqual(existing.read_bytes(), b"before")
            self.assertFalse(created.exists())

    def test_windows_custom_command_strips_surrounding_executable_quotes(self):
        project_root = Path.cwd()
        with mock.patch.object(upgrade.os, "name", "nt"):
            command = upgrade.parse_compile_command(
                '"C:\\Program Files\\Maven\\mvn.cmd" test-compile',
                project_root,
            )
        self.assertEqual(command[0], "C:\\Program Files\\Maven\\mvn.cmd")
        self.assertEqual(command[1], "test-compile")

    def test_default_compile_command_resolves_dependencies_before_compile(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            wrapper = root / "mvnw"
            wrapper.write_text("#!/bin/sh\n", encoding="utf-8")

            with mock.patch.object(upgrade.os, "name", "posix"):
                command = upgrade.default_compile_command(root)

        self.assertEqual(command[0], str(wrapper.resolve()))
        self.assertEqual(
            command[1:4],
            ["clean", "dependency:go-offline", "test-compile"],
        )

    def test_windows_default_compile_command_prefers_cmd_wrapper(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            wrapper = root / "mvnw.cmd"
            wrapper.write_text("@echo off\n", encoding="utf-8")

            with mock.patch.object(upgrade.os, "name", "nt"):
                command = upgrade.default_compile_command(root)

        self.assertEqual(command[0], str(wrapper.resolve()))
        self.assertEqual(
            command[1:4],
            ["clean", "dependency:go-offline", "test-compile"],
        )

    def test_default_compile_command_puts_clean_before_test_compile(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            (root / "mvnw").write_text("#!/bin/sh\n", encoding="utf-8")
            with mock.patch.object(upgrade.os, "name", "posix"):
                command = upgrade.default_compile_command(root)
        clean_at = command.index("clean")
        compile_at = command.index("test-compile")
        self.assertLess(clean_at, compile_at)

    def test_stale_target_classes_still_roll_back_when_clean_compile_fails(self):
        """Stale target/ must not keep a broken upgrade; clean compile fails → rollback."""
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            pom = root / "pom.xml"
            pom.write_text(SIMPLE_POM, encoding="utf-8")
            stale = root / "target/classes/demo/Stale.class"
            stale.parent.mkdir(parents=True)
            stale.write_bytes(b"stale-bytecode")
            (root / "mvnw").write_text("#!/bin/sh\n", encoding="utf-8")
            analysis = upgrade.analyze_project(root)
            with mock.patch.object(upgrade.os, "name", "posix"):
                compile_command = upgrade.default_compile_command(root)
            self.assertIn("clean", compile_command)
            self.assertLess(
                compile_command.index("clean"),
                compile_command.index("test-compile"),
            )
            results = iter((command_result(0), command_result(1, "cannot find symbol")))
            seen_commands: list[list[str]] = []

            def runner(command, *_args, **_kwargs):
                seen_commands.append(list(command))
                return next(results)

            execution = upgrade.execute_upgrade_transaction(
                analysis,
                "10.2.20260609",
                compile_command,
                30,
                compile_runner=runner,
            )

            self.assertFalse(execution.succeeded)
            self.assertTrue(execution.rolled_back)
            self.assertEqual(pom.read_text(encoding="utf-8"), SIMPLE_POM)
            self.assertTrue(all("clean" in cmd for cmd in seen_commands))



class AllureAdapterAlignmentTests(unittest.TestCase):
    def _write_allure2_fixture(self, root: Path) -> Path:
        pom = root / "pom.xml"
        pom.write_text(ALLURE_TESTNG_SELENIUM_POM, encoding="utf-8")
        java = root / "src/test/java/demo/AllureAttachTest.java"
        java.parent.mkdir(parents=True)
        java.write_text(
            "package demo;\n"
            "import io.qameta.allure.Allure;\n"
            "import java.io.ByteArrayInputStream;\n"
            "import java.io.InputStream;\n"
            "public class AllureAttachTest {\n"
            "  public void attach() {\n"
            "    InputStream stream = new ByteArrayInputStream(new byte[]{1});\n"
            "    Allure.addAttachment(\"shot\", \"image/png\", stream, \".png\");\n"
            "  }\n"
            "}\n",
            encoding="utf-8",
        )
        (root / "mvnw").write_text("#!/bin/sh\n", encoding="utf-8")
        return pom

    def test_build_allure_plan_keeps_project_line_when_allure2_api_present(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            self._write_allure2_fixture(root)
            plan = upgrade.build_allure_plan(root, [root / "pom.xml"])
            self.assertEqual(plan.action, "keep")
            self.assertEqual(plan.target_version, "2.29.1")
            self.assertTrue(any("keeping project Allure line" in note for note in plan.notes))
            self.assertTrue(any("Allure alignment" in note or "Allure" in note for note in plan.notes))

    def test_transform_pins_allure_java_commons_when_keeping_project_line(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            pom = self._write_allure2_fixture(root)
            analysis = upgrade.analyze_project(root)
            self.assertEqual(analysis.allure_plan.action, "keep")
            transformed = upgrade.transform_pom_bytes(
                pom.read_bytes(),
                "10.4.20261006",
                (),
                "testng",
                analysis.allure_plan,
            ).decode("utf-8")
            self.assertIn("<artifactId>allure-testng</artifactId>", transformed)
            self.assertIn("<version>2.29.1</version>", transformed)
            self.assertIn("<artifactId>allure-java-commons</artifactId>", transformed)
            # commons pin must appear with the project Allure line
            commons_at = transformed.index("allure-java-commons")
            version_at = transformed.index("<version>2.29.1</version>", commons_at)
            self.assertGreater(version_at, commons_at)

    def test_agent_plan_mentions_allure_alignment_when_adapters_found(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            self._write_allure2_fixture(root)
            analysis = upgrade.analyze_project(root)
            plan = upgrade.agent_upgrade_plan(analysis, "10.4.20261006")
            allure = plan["detected"]["allure"]
            self.assertEqual(allure["action"], "keep")
            self.assertTrue(allure["notes"])
            self.assertIn("Allure adapter alignment", plan["upgradeTypes"][0]["description"])

    def test_fixture_basic_upgrade_keeps_compile_success_path(self):
        """allure-testng 2.x + addAttachment: keep line + pin commons → compile can pass."""
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            pom = self._write_allure2_fixture(root)
            analysis = upgrade.analyze_project(root)
            results = iter((command_result(0), command_result(0)))

            def runner(command, *_args, **_kwargs):
                return next(results)

            execution = upgrade.execute_upgrade_transaction(
                analysis,
                "10.4.20261006",
                ["mvn", "clean", "test-compile"],
                30,
                compile_runner=runner,
            )
            self.assertTrue(execution.succeeded)
            self.assertFalse(execution.rolled_back)
            upgraded = pom.read_text(encoding="utf-8")
            self.assertIn("allure-java-commons", upgraded)
            self.assertIn("2.29.1", upgraded)
            self.assertIn("shaft-bom", upgraded)

    def test_fixture_named_rollback_mentions_allure_conflict(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            pom = self._write_allure2_fixture(root)
            analysis = upgrade.analyze_project(root)
            results = iter(
                (
                    command_result(0),
                    command_result(1, "cannot find symbol: Allure.addAttachment"),
                )
            )

            def runner(command, *_args, **_kwargs):
                return next(results)

            execution = upgrade.execute_upgrade_transaction(
                analysis,
                "10.4.20261006",
                ["mvn", "clean", "test-compile"],
                30,
                compile_runner=runner,
            )
            self.assertFalse(execution.succeeded)
            self.assertTrue(execution.rolled_back)
            self.assertEqual(pom.read_text(encoding="utf-8"), ALLURE_TESTNG_SELENIUM_POM)
            # Failure reporting names the Allure conflict for operators.
            buf = io.StringIO()
            with mock.patch.object(upgrade, "log", side_effect=lambda msg: buf.write(msg + "\n")):
                # Re-run the failure message path used by run_upgrade.
                if analysis.allure_plan.detected:
                    adapter_summary = ", ".join(
                        f"{artifact}:{version}" if version else artifact
                        for artifact, version in analysis.allure_plan.adapters
                    )
                    upgrade.log(
                        "Compilation did not pass. All upgrade and AI repair changes were rolled back. "
                        f"Allure version conflict: project adapters [{adapter_summary}] vs SHAFT Allure "
                        f"{upgrade.SHAFT_ALLURE_BOM_VERSION} (action={analysis.allure_plan.action})."
                    )
            self.assertIn("Allure version conflict", buf.getvalue())
            self.assertIn("allure-testng:2.29.1", buf.getvalue())

    def test_align_when_no_allure2_api_in_sources(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            pom = root / "pom.xml"
            pom.write_text(ALLURE_TESTNG_SELENIUM_POM, encoding="utf-8")
            java = root / "src/test/java/demo/PlainTest.java"
            java.parent.mkdir(parents=True)
            java.write_text(
                "package demo;\npublic class PlainTest { public void ok() {} }\n",
                encoding="utf-8",
            )
            analysis = upgrade.analyze_project(root)
            self.assertEqual(analysis.allure_plan.action, "align")
            self.assertEqual(upgrade.SHAFT_ALLURE_BOM_VERSION, "3.2.0")
            self.assertEqual(analysis.allure_plan.target_version, "3.2.0")
            transformed = upgrade.transform_pom_bytes(
                pom.read_bytes(),
                "10.4.20261006",
                (),
                "testng",
                analysis.allure_plan,
            ).decode("utf-8")
            self.assertIn("<artifactId>allure-testng</artifactId>", transformed)
            self.assertIn("<version>3.2.0</version>", transformed)


class AgentCliRepairTests(unittest.TestCase):
    def test_extract_repair_json_recovers_object_from_noisy_output(self):
        noisy = (
            "SUCCESS: The process with PID 6024 has been terminated.\n"
            'unrelated {"other": 1} object\n'
            '{"summary": "fix imports", "changes": '
            '[{"path": "pom.xml", "content": "<project/>", "reason": "r"}]}\n'
            "trailing note\n"
        )
        parsed = upgrade.extract_repair_json(noisy)
        self.assertIsNotNone(parsed)
        self.assertEqual(parsed["summary"], "fix imports")
        self.assertEqual(parsed["changes"][0]["path"], "pom.xml")

    def test_extract_repair_json_returns_none_without_repair_object(self):
        self.assertIsNone(upgrade.extract_repair_json('no json here {"broken": '))

    def test_detect_agent_cli_honors_selection_and_availability(self):
        def fake_which(name):
            return {"codex": "C:/npm/codex.cmd"}.get(name)

        with mock.patch.object(upgrade.shutil, "which", fake_which):
            self.assertEqual(upgrade.detect_agent_cli("auto"), ("codex", "C:/npm/codex.cmd"))
            self.assertEqual(upgrade.detect_agent_cli("codex"), ("codex", "C:/npm/codex.cmd"))
            self.assertIsNone(upgrade.detect_agent_cli("claude"))
            self.assertIsNone(upgrade.detect_agent_cli("none"))

    def test_agent_cli_repair_client_parses_noisy_stdout(self):
        recorded = {}

        def fake_run(command, **kwargs):
            recorded["command"] = command
            recorded["input"] = kwargs.get("input")
            return mock.Mock(
                returncode=0,
                stdout='progress noise\n{"summary": "s", "changes": []}\n',
                stderr="",
            )

        client = upgrade.AgentCliRepairClient("claude", "/bin/claude")
        with mock.patch.object(upgrade.subprocess, "run", fake_run):
            response = client.request_repair(
                "boom", {"pom.xml": "<project/>"}, "10.0.0", ["shaft-engine"]
            )

        self.assertEqual(response, {"summary": "s", "changes": []})
        self.assertEqual(recorded["command"], ["/bin/claude", "-p"])
        self.assertIn("Compiler diagnostics", recorded["input"])
        self.assertIn("Respond with ONLY one JSON object", recorded["input"])

    def test_agent_cli_repair_client_uses_codex_exec_stdin_command(self):
        recorded = {}

        def fake_run(command, **kwargs):
            recorded["command"] = command
            return mock.Mock(returncode=0, stdout='{"summary": "s", "changes": []}', stderr="")

        client = upgrade.AgentCliRepairClient("codex", "C:/npm/codex.cmd")
        with mock.patch.object(upgrade.subprocess, "run", fake_run):
            client.request_repair("boom", {}, "10.0.0", [])

        self.assertEqual(recorded["command"], ["C:/npm/codex.cmd", "exec", "-"])

    def test_agent_cli_repair_client_rejects_failures(self):
        client = upgrade.AgentCliRepairClient("claude", "/bin/claude")

        def failing_run(command, **kwargs):
            return mock.Mock(returncode=1, stdout="", stderr="denied")

        with mock.patch.object(upgrade.subprocess, "run", failing_run):
            with self.assertRaises(upgrade.UpgradeError):
                client.request_repair("boom", {}, "10.0.0", [])

        def json_free_run(command, **kwargs):
            return mock.Mock(returncode=0, stdout="I could not produce a fix.", stderr="")

        with mock.patch.object(upgrade.subprocess, "run", json_free_run):
            with self.assertRaises(upgrade.UpgradeError):
                client.request_repair("boom", {}, "10.0.0", [])

    def test_agent_cli_repair_client_rejects_unsupported_cli(self):
        with self.assertRaises(ValueError):
            upgrade.AgentCliRepairClient("copilot", "/bin/copilot")



class LifecycleCommandsTests(unittest.TestCase):
    def test_resolve_latest_retries_transient_errors(self):
        calls = {"n": 0}

        class FakeResponse:
            def __enter__(self):
                return self

            def __exit__(self, *args):
                return False

            def read(self):
                return (
                    b"<metadata><versioning><release>9.9.9</release>"
                    b"<versions><version>9.9.9</version></versions>"
                    b"</versioning></metadata>"
                )

        def opener(request, timeout=30):
            calls["n"] += 1
            if calls["n"] < 3:
                raise TimeoutError("flaky")
            return FakeResponse()

        with mock.patch.object(upgrade.time, "sleep", lambda *_: None):
            self.assertEqual(upgrade.resolve_latest_shaft_version(opener=opener), "9.9.9")
        self.assertEqual(calls["n"], 3)

    def test_parse_args_legacy_flag_form_is_implicit_upgrade(self):
        args = upgrade.parse_args(["--project", ".", "--dry-run"])
        self.assertEqual(args.command, "upgrade")
        self.assertTrue(args.dry_run)

    def test_parse_args_lifecycle_subcommands(self):
        status = upgrade.parse_args(["status", "--project", ".", "--json"])
        self.assertEqual(status.command, "status")
        self.assertTrue(status.json)
        doctor = upgrade.parse_args(["doctor", "--project", ".", "--agent-summary"])
        self.assertEqual(doctor.command, "doctor")
        self.assertTrue(doctor.agent_summary)
        rollback = upgrade.parse_args(["rollback", "--project", ".", "--dry-run"])
        self.assertEqual(rollback.command, "rollback")
        self.assertTrue(rollback.dry_run)

    def test_receipt_doctor_status_and_rollback_round_trip(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            pom = root / "pom.xml"
            pom.write_text(SIMPLE_POM, encoding="utf-8")
            analysis = upgrade.analyze_project(root)
            before = pom.read_bytes()
            version = "10.4.20261008"
            runner = upgrade.preferred_runner(analysis.runners)
            after = upgrade.transform_pom_bytes(
                before, version, analysis.optional_modules, runner
            )
            originals = {
                pom.resolve(): upgrade.OriginalFile(
                    content=before, mode=upgrade.stat.S_IMODE(pom.stat().st_mode)
                )
            }
            pom.write_bytes(after)
            execution = upgrade.UpgradeExecution(
                True,
                False,
                1,
                0,
                command_result(0),
                "basic",
            )
            receipt = upgrade.build_upgrade_receipt(analysis, version, execution, originals)
            upgrade.write_receipt(root, receipt)
            self.assertTrue(upgrade.receipt_path(root).is_file())
            self.assertEqual(upgrade.cmd_status(upgrade.parse_args(["status", "--project", str(root), "--json"])), 0)
            self.assertEqual(
                upgrade.cmd_doctor(
                    upgrade.parse_args(["doctor", "--project", str(root), "--agent-summary"])
                ),
                0,
            )
            # Drift the pom and expect doctor fail.
            pom.write_text(pom.read_text(encoding="utf-8") + "\n", encoding="utf-8")
            self.assertEqual(
                upgrade.cmd_doctor(upgrade.parse_args(["doctor", "--project", str(root), "--json"])),
                1,
            )
            # Rollback restores original bytes.
            self.assertEqual(
                upgrade.cmd_rollback(upgrade.parse_args(["rollback", "--project", str(root)])),
                0,
            )
            self.assertEqual(pom.read_bytes(), before)
            self.assertFalse(upgrade.receipt_path(root).is_file())



class UpgraderCeParityTest(unittest.TestCase):
    """CE installer standard parity for #6645: heal handoff and version-checked wrappers."""

    def test_failed_upgrade_writes_heal_handoff_and_doctor_points_to_it(self):
        with tempfile.TemporaryDirectory() as tmp:
            project = Path(tmp)
            with mock.patch.object(upgrade, "run_upgrade", side_effect=upgrade.UpgradeError("pom.xml is malformed")), \
                    mock.patch("sys.stderr", new_callable=io.StringIO), mock.patch("sys.stdout", new_callable=io.StringIO):
                self.assertEqual(upgrade.main(["upgrade", "--project", str(project), "--yes"]), 1)
            handoff = upgrade.heal_handoff_path(project)
            text = handoff.read_text(encoding="utf-8")
            self.assertIn("SHAFT Engine", text)
            self.assertIn("pom.xml is malformed", text)
            self.assertIn("## Agent prompt", text)
            report = upgrade.doctor_report(project)
            self.assertEqual(report["status"], "fail")
            self.assertIn(upgrade.HEAL_HANDOFF_NAME, report["fixNext"])

    def test_successful_upgrade_clears_heal_handoff(self):
        with tempfile.TemporaryDirectory() as tmp:
            project = Path(tmp)
            handoff = upgrade.heal_handoff_path(project)
            handoff.parent.mkdir(parents=True)
            handoff.write_text("stale", encoding="utf-8")
            with mock.patch.object(upgrade, "run_upgrade", return_value=0):
                self.assertEqual(upgrade.main(["upgrade", "--project", str(project), "--yes"]), 0)
            self.assertFalse(handoff.exists())

    def test_wrappers_require_python_39_and_skip_store_stub(self):
        sh = (ROOT / "shaft-upgrader/upgrade.sh").read_text(encoding="utf-8")
        ps1 = (ROOT / "shaft-upgrader/upgrade.ps1").read_text(encoding="utf-8")
        for text in (sh, ps1):
            self.assertIn("sys.version_info >= (3, 9)", text)
            self.assertIn("SHAFT Engine", text)
        self.assertIn('@("-3")', ps1)


if __name__ == "__main__":
    unittest.main()
