import os
import tempfile
import unittest
import urllib.error
from pathlib import Path
from unittest import mock

import sys as _sys; from pathlib import Path as _Path; _sys.path.insert(0, str(_Path(__file__).resolve().parents[2]))  # noqa: E402,E702 - self-locating under python3 -I (#7197)
from scripts.ci.check_maven_release_version import (
    github_release_exists,
    main,
    publication_url,
    release_exists,
)


class CheckMavenReleaseVersionTest(unittest.TestCase):
    def setUp(self):
        self.temp_dir = tempfile.TemporaryDirectory()
        self.pom = Path(self.temp_dir.name) / "pom.xml"
        self.pom.write_text(
            '<project xmlns="http://maven.apache.org/POM/4.0.0">'
            "<modelVersion>4.0.0</modelVersion>"
            "<groupId>io.github.shafthq</groupId>"
            "<artifactId>shaft-parent</artifactId>"
            "<version>1.2.3</version>"
            "</project>",
            encoding="utf-8",
        )

    def tearDown(self):
        self.temp_dir.cleanup()

    def test_builds_parent_publication_url(self):
        coordinate, url = publication_url(self.pom, "https://repo.example/maven2/")

        self.assertEqual(coordinate, "io.github.shafthq:shaft-parent:1.2.3")
        self.assertEqual(
            url,
            "https://repo.example/maven2/io/github/shafthq/shaft-parent/"
            "1.2.3/shaft-parent-1.2.3.pom",
        )

    @mock.patch("scripts.ci.check_maven_release_version.urllib.request.urlopen")
    def test_existing_parent_coordinate_stops_release(self, urlopen):
        urlopen.return_value.__enter__.return_value = object()

        coordinate, exists = release_exists(self.pom)

        self.assertEqual(coordinate, "io.github.shafthq:shaft-parent:1.2.3")
        self.assertTrue(exists)

    @mock.patch("scripts.ci.check_maven_release_version.urllib.request.urlopen")
    def test_missing_parent_coordinate_allows_release(self, urlopen):
        urlopen.side_effect = urllib.error.HTTPError(
            "https://repo.example", 404, "Not Found", {}, None
        )

        _, exists = release_exists(self.pom)

        self.assertFalse(exists)

    @mock.patch("scripts.ci.check_maven_release_version.urllib.request.urlopen")
    def test_central_error_fails_closed(self, urlopen):
        urlopen.side_effect = urllib.error.HTTPError(
            "https://repo.example", 503, "Unavailable", {}, None
        )

        with self.assertRaisesRegex(RuntimeError, "HTTP 503"):
            release_exists(self.pom)

    @mock.patch("scripts.ci.check_maven_release_version.urllib.request.urlopen")
    def test_github_output_reports_already_released_without_failing(self, urlopen):
        urlopen.return_value.__enter__.return_value = object()
        output_path = Path(self.temp_dir.name) / "github_output.txt"

        exit_code = main([
            "--pom", str(self.pom),
            "--github-output", str(output_path),
        ])

        self.assertEqual(exit_code, 0)
        self.assertEqual(output_path.read_text(encoding="utf-8"), "already_released=true\n")

    @mock.patch("scripts.ci.check_maven_release_version.urllib.request.urlopen")
    def test_github_output_reports_available_version(self, urlopen):
        urlopen.side_effect = urllib.error.HTTPError(
            "https://repo.example", 404, "Not Found", {}, None
        )
        output_path = Path(self.temp_dir.name) / "github_output.txt"

        exit_code = main([
            "--pom", str(self.pom),
            "--github-output", str(output_path),
        ])

        self.assertEqual(exit_code, 0)
        self.assertEqual(output_path.read_text(encoding="utf-8"), "already_released=false\n")

    @mock.patch("scripts.ci.check_maven_release_version.urllib.request.urlopen")
    def test_github_output_still_raises_on_genuine_errors(self, urlopen):
        urlopen.side_effect = urllib.error.HTTPError(
            "https://repo.example", 503, "Unavailable", {}, None
        )
        output_path = Path(self.temp_dir.name) / "github_output.txt"

        with self.assertRaisesRegex(RuntimeError, "HTTP 503"):
            main(["--pom", str(self.pom), "--github-output", str(output_path)])

        self.assertFalse(output_path.exists())

    def test_without_pom_falls_back_to_missing_file_error(self):
        with self.assertRaises(FileNotFoundError):
            main(["--pom", str(Path(self.temp_dir.name) / "missing-pom.xml")])

    @mock.patch.dict(os.environ, {"GH_TOKEN": "tok-123"}, clear=False)
    @mock.patch("scripts.ci.check_maven_release_version.urllib.request.urlopen")
    def test_central_and_github_release_exist_marks_already_released(self, urlopen):
        urlopen.return_value.__enter__.return_value = object()
        output_path = Path(self.temp_dir.name) / "github_output.txt"

        exit_code = main([
            "--pom", str(self.pom),
            "--github-output", str(output_path),
            "--github-repository", "AutomatestHQ/shaft",
        ])

        self.assertEqual(exit_code, 0)
        self.assertEqual(
            output_path.read_text(encoding="utf-8"),
            "central_already_released=true\nalready_released=true\n",
        )
        self.assertEqual(urlopen.call_count, 2)
        gh_request = urlopen.call_args_list[1].args[0]
        self.assertEqual(
            gh_request.full_url,
            "https://api.github.com/repos/AutomatestHQ/shaft/releases/tags/1.2.3",
        )
        self.assertEqual(gh_request.get_header("Authorization"), "Bearer tok-123")

    @mock.patch("scripts.ci.check_maven_release_version.urllib.request.urlopen")
    def test_central_exists_and_github_release_missing_continues_release(self, urlopen):
        central_ok = mock.MagicMock()
        central_ok.__enter__.return_value = object()
        urlopen.side_effect = [
            central_ok,
            urllib.error.HTTPError("https://api.github.com", 404, "Not Found", {}, None),
        ]
        output_path = Path(self.temp_dir.name) / "github_output.txt"

        exit_code = main([
            "--pom", str(self.pom),
            "--github-output", str(output_path),
            "--github-repository", "AutomatestHQ/shaft",
        ])

        self.assertEqual(exit_code, 0)
        self.assertEqual(
            output_path.read_text(encoding="utf-8"),
            "central_already_released=true\nalready_released=false\n",
        )

    @mock.patch("scripts.ci.check_maven_release_version.urllib.request.urlopen")
    def test_central_missing_with_github_repository_skips_github_api(self, urlopen):
        urlopen.side_effect = urllib.error.HTTPError(
            "https://repo.example", 404, "Not Found", {}, None
        )
        output_path = Path(self.temp_dir.name) / "github_output.txt"

        exit_code = main([
            "--pom", str(self.pom),
            "--github-output", str(output_path),
            "--github-repository", "AutomatestHQ/shaft",
        ])

        self.assertEqual(exit_code, 0)
        self.assertEqual(
            output_path.read_text(encoding="utf-8"),
            "central_already_released=false\nalready_released=false\n",
        )
        self.assertEqual(urlopen.call_count, 1)

    @mock.patch("scripts.ci.check_maven_release_version.urllib.request.urlopen")
    def test_central_exists_and_github_error_fails_closed_without_output(self, urlopen):
        central_ok = mock.MagicMock()
        central_ok.__enter__.return_value = object()
        urlopen.side_effect = [
            central_ok,
            urllib.error.HTTPError("https://api.github.com", 503, "Unavailable", {}, None),
        ]
        output_path = Path(self.temp_dir.name) / "github_output.txt"

        with self.assertRaisesRegex(RuntimeError, "HTTP 503"):
            main([
                "--pom", str(self.pom),
                "--github-output", str(output_path),
                "--github-repository", "AutomatestHQ/shaft",
            ])

        self.assertFalse(output_path.exists())

    @mock.patch("scripts.ci.check_maven_release_version.urllib.request.urlopen")
    def test_github_release_exists_uses_custom_api_url_without_token(self, urlopen):
        urlopen.return_value.__enter__.return_value = object()

        self.assertTrue(
            github_release_exists(
                "AutomatestHQ/shaft", "1.2.3", api_url="https://ghe.example/api/v3/"
            )
        )
        request = urlopen.call_args.args[0]
        self.assertEqual(
            request.full_url,
            "https://ghe.example/api/v3/repos/AutomatestHQ/shaft/releases/tags/1.2.3",
        )
        self.assertIsNone(request.get_header("Authorization"))


if __name__ == "__main__":
    unittest.main()
