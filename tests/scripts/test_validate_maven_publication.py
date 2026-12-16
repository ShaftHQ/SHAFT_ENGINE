import importlib.util
import tempfile
import unittest
import zipfile
import xml.etree.ElementTree as ET
from pathlib import Path

MODULE_PATH = Path(__file__).resolve().parents[2] / "scripts" / "ci" / "validate_maven_publication.py"
SPEC = importlib.util.spec_from_file_location("validate_maven_publication", MODULE_PATH)
MODULE = importlib.util.module_from_spec(SPEC)
assert SPEC.loader
SPEC.loader.exec_module(MODULE)


class MavenPublicationValidationTest(unittest.TestCase):
    def test_setup_infrastructure_is_a_published_reactor_and_bom_module(self):
        parent = MODULE._parse(MODULE.ROOT / "pom.xml")
        modules = {
            MODULE._text(module, ".")
            for module in parent.findall("m:modules/m:module", MODULE.NS)
        }
        bom = MODULE._parse(MODULE.ROOT / "shaft-bom" / "pom.xml")
        bom_artifacts = {
            MODULE._text(dependency, "m:artifactId")
            for dependency in bom.findall(
                "m:dependencyManagement/m:dependencies/m:dependency", MODULE.NS
            )
        }

        self.assertIn("shaft-infrastructure", modules)
        self.assertIn("shaft-infrastructure", MODULE.PUBLIC_ARTIFACTS)
        self.assertIn("shaft-infrastructure", bom_artifacts)
        for fixture in ("bom", "combined-modules"):
            fixture_pom = MODULE._parse(
                MODULE.ROOT / "tools" / "modularization" / "consumer-fixtures" / fixture / "pom.xml"
            )
            dependency = next(
                dependency
                for dependency in fixture_pom.findall("m:dependencies/m:dependency", MODULE.NS)
                if MODULE._text(dependency, "m:artifactId") == "shaft-infrastructure"
            )
            self.assertIsNone(dependency.find("m:version", MODULE.NS))

    def test_repository_publication_contract_is_valid(self):
        self.assertEqual(MODULE.validate_publication(), [])

    def test_central_publisher_before_0_12_0_keeps_maven_310_bookkeeping(self):
        self.assertFalse(MODULE.central_publishing_drops_maven_310_bookkeeping("0.11.0"))
        self.assertFalse(MODULE.central_publishing_drops_maven_310_bookkeeping(""))
        self.assertTrue(MODULE.central_publishing_drops_maven_310_bookkeeping("0.12.0"))
        self.assertTrue(MODULE.central_publishing_drops_maven_310_bookkeeping("0.12.1"))
        self.assertTrue(MODULE.central_publishing_drops_maven_310_bookkeeping("1.0"))

    def test_downgraded_central_publisher_is_rejected(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            self._copy_contract(root)
            pom = root / "pom.xml"
            document = ET.parse(pom)
            version = document.getroot().find(
                "m:build/m:pluginManagement/m:plugins/m:plugin"
                "[m:artifactId='central-publishing-maven-plugin']/m:version",
                MODULE.NS,
            )
            self.assertIsNotNone(version)
            version.text = "0.11.0"
            document.write(pom, encoding="utf-8", xml_declaration=True)
            errors = MODULE.validate_publication(root)
            self.assertTrue(any("maven-metadata-local.xml" in error and "0.11.0" in error
                                for error in errors))

    def test_bom_rejects_unpublished_artifact(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            self._copy_contract(root)
            bom = root / "shaft-bom" / "pom.xml"
            bom.write_text(bom.read_text(encoding="utf-8").replace(
                "</dependencies>",
                "<dependency><groupId>io.github.shafthq</groupId>"
                "<artifactId>missing-module</artifactId><version>1</version></dependency></dependencies>",
                1,
            ), encoding="utf-8")
            self.assertTrue(any("unpublished" in error for error in MODULE.validate_publication(root)))

    def test_rejects_signing_before_aggregate_sbom_attachment(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            self._copy_contract(root)
            pom = root / "pom.xml"
            document = ET.parse(pom)
            plugins = document.getroot().find("m:build/m:plugins", MODULE.NS)
            self.assertIsNotNone(plugins)
            plugin_list = list(plugins)
            sbom = next(plugin for plugin in plugin_list
                        if MODULE._text(plugin, "m:artifactId") == "cyclonedx-maven-plugin")
            gpg = next(plugin for plugin in plugin_list
                       if MODULE._text(plugin, "m:artifactId") == "maven-gpg-plugin")
            plugins.remove(sbom)
            plugins.insert(list(plugins).index(gpg) + 1, sbom)
            document.write(pom, encoding="utf-8", xml_declaration=True)
            self.assertTrue(any("attached before Maven GPG" in error
                                for error in MODULE.validate_publication(root)))

    def test_rejects_non_inherited_central_publishing(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            self._copy_contract(root)
            pom = root / "pom.xml"
            document = ET.parse(pom)
            central = document.getroot().find(
                "m:build/m:plugins/m:plugin[m:artifactId='central-publishing-maven-plugin']",
                MODULE.NS,
            )
            self.assertIsNotNone(central)
            ET.SubElement(central, f"{{{MODULE.NS['m']}}}inherited").text = "false"
            document.write(pom, encoding="utf-8", xml_declaration=True)
            self.assertTrue(any("inherited" in error for error in MODULE.validate_publication(root)))

    def test_rejects_javadocs_workflow_without_per_module_generation(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            self._copy_contract(root)
            workflow = root / ".github" / "workflows" / "publishJavaDocs.yml"
            workflow.write_text(
                workflow.read_text(encoding="utf-8").replace(
                    "mvn --batch-mode javadoc:javadoc && ",
                    "",
                ),
                encoding="utf-8",
            )
            self.assertTrue(any("generate per-module JavaDocs" in error
                                for error in MODULE.validate_publication(root)))

    def test_signed_outputs_require_aggregate_sbom_signature(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            self._copy_contract(root)
            self._create_outputs(root, include_signatures=True)
            (root / "target" / "bom.json.asc").unlink()
            self.assertIn("missing signature: target/bom.json.asc",
                          MODULE.validate_publication(root, True, True))

    def test_bundle_contains_central_layout(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            self._copy_contract(root)
            version = MODULE._version(root)
            self._create_outputs(root, include_signatures=True)
            bundle = root / "bundle.zip"
            MODULE.create_bundle(bundle, root, require_signatures=True)
            with zipfile.ZipFile(bundle) as archive:
                names = set(archive.namelist())
            self.assertIn(f"io/github/shafthq/shaft-engine/{version}/shaft-engine-{version}.jar", names)
            self.assertIn(
                f"io/github/shafthq/shaft-pilot-core/{version}/shaft-pilot-core-{version}.jar",
                names,
            )
            self.assertIn(
                f"io/github/shafthq/shaft-capture/{version}/shaft-capture-{version}.jar",
                names,
            )
            self.assertIn(f"io/github/shafthq/shaft-ai/{version}/shaft-ai-{version}.jar", names)
            self.assertIn(f"io/github/shafthq/SHAFT_ENGINE/{version}/SHAFT_ENGINE-{version}.pom", names)
            sbom = f"io/github/shafthq/shaft-parent/{version}/shaft-parent-{version}-cyclonedx.json"
            self.assertIn(sbom, names)
            self.assertIn(f"{sbom}.asc", names)

    def test_rejects_missing_license_metadata(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            self._copy_contract(root)
            pom = root / "shaft-engine" / "pom.xml"
            document = ET.parse(pom)
            licenses = document.getroot().find("m:licenses", MODULE.NS)
            self.assertIsNotNone(licenses)
            document.getroot().remove(licenses)
            document.write(pom, encoding="utf-8", xml_declaration=True)
            self.assertTrue(any("MIT License" in error and "shaft-engine" in error
                                for error in MODULE.validate_publication(root)))

    def test_rejects_forbidden_source_jar_content(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            self._copy_contract(root)
            self._create_outputs(root)
            version = MODULE._version(root)
            source_jar = root / "shaft-engine" / "target" / f"shaft-engine-{version}-sources.jar"
            with zipfile.ZipFile(source_jar, "a") as archive:
                archive.writestr("C:/workspace/target/reports/apidocs/index.html", "<html></html>")
            self.assertTrue(any("absolute path" in error or "forbidden entry" in error
                                for error in MODULE.validate_publication(root, True)))

    def test_accepts_shaded_third_party_paths_with_forbidden_substrings(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            jar_path = Path(temp_dir) / "sample.jar"
            with zipfile.ZipFile(jar_path, "w") as archive:
                archive.writestr("org/openqa/selenium/devtools/v148/target/Target.class", b"")
                archive.writestr("io/appium/java_client/driverscripts/ScriptOptions.class", b"")
                archive.writestr("groovyjarjarantlr4/v4/codegen/target/CodeGenerator.class", b"")
            self.assertEqual(MODULE.validate_jar_contents("shaft-cli", None, jar_path), [])

    def test_rejects_root_level_forbidden_entries(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            jar_path = Path(temp_dir) / "sample.jar"
            with zipfile.ZipFile(jar_path, "w") as archive:
                archive.writestr("target/classes/Foo.class", b"")
                archive.writestr("scripts/ci/x.py", b"")
            errors = MODULE.validate_jar_contents("shaft-cli", None, jar_path)
            self.assertEqual(len(errors), 2)

    @staticmethod
    def _create_outputs(root, include_signatures=False):
        version = MODULE._version(root)
        for artifact, (pom_path, packaging) in MODULE.PUBLIC_ARTIFACTS.items():
            target = (root / pom_path).parent / "target"
            target.mkdir(exist_ok=True)
            if include_signatures:
                (target / f"{artifact}-{version}.pom.asc").write_bytes(b"signature")
            if packaging in ("jar", "maven-plugin"):
                for suffix in ("", "-sources", "-javadoc"):
                    output = target / f"{artifact}-{version}{suffix}.jar"
                    with zipfile.ZipFile(output, "w") as archive:
                        archive.writestr("META-INF/MANIFEST.MF", "Manifest-Version: 1.0\n")
                        if suffix == "-sources":
                            archive.writestr("com/example/Sample.java", "package com.example; class Sample {}\n")
                        elif suffix == "-javadoc":
                            archive.writestr("index.html", "<html></html>\n")
                        else:
                            archive.writestr("com/example/Sample.class", b"")
                            if artifact == "shaft-mcp":
                                archive.writestr(
                                    "META-INF/shaft-mcp/runtime-dependencies.txt",
                                    "The following files have been resolved:\n"
                                    "   org.example:runtime:jar:1.0.0:runtime\n",
                                )
                    if include_signatures:
                        output.with_name(output.name + ".asc").write_bytes(b"signature")
        (root / "target").mkdir(exist_ok=True)
        (root / "target" / "bom.json").write_text("{}", encoding="utf-8")
        if include_signatures:
            (root / "target" / "bom.json.asc").write_bytes(b"signature")

    @staticmethod
    def _copy_contract(root):
        import shutil
        source = MODULE.ROOT
        for relative in [Path("pom.xml"), Path(".github/workflows/mavenCentral_cd.yml"),
                         Path(".github/workflows/publishJavaDocs.yml"),
                         Path("report-aggregate/pom.xml"), Path("shaft-bom/pom.xml")]:
            destination = root / relative
            destination.parent.mkdir(parents=True, exist_ok=True)
            shutil.copy2(source / relative, destination)
        for _, (pom_path, _) in MODULE.PUBLIC_ARTIFACTS.items():
            destination = root / pom_path
            destination.parent.mkdir(parents=True, exist_ok=True)
            shutil.copy2(source / pom_path, destination)


if __name__ == "__main__":
    unittest.main()
