#!/usr/bin/env python3
"""Stop a release before setup when its Maven Central version already exists."""

from __future__ import annotations

import argparse
import os
import urllib.error
import urllib.request
import xml.etree.ElementTree as ET
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
DEFAULT_REPOSITORY = "https://repo.maven.apache.org/maven2"
DEFAULT_GITHUB_API = "https://api.github.com"
NS = {"m": "http://maven.apache.org/POM/4.0.0"}


def publication_url(pom_path: Path, repository_url: str = DEFAULT_REPOSITORY) -> tuple[str, str]:
    project = ET.parse(pom_path).getroot()
    group_id = project.findtext("m:groupId", namespaces=NS)
    artifact_id = project.findtext("m:artifactId", namespaces=NS)
    version = project.findtext("m:version", namespaces=NS)
    if not all((group_id, artifact_id, version)):
        raise ValueError(f"{pom_path} must declare groupId, artifactId, and version")

    group_path = group_id.strip().replace(".", "/")
    artifact_id = artifact_id.strip()
    version = version.strip()
    coordinate = f"{group_id.strip()}:{artifact_id}:{version}"
    path = f"{group_path}/{artifact_id}/{version}/{artifact_id}-{version}.pom"
    return coordinate, f"{repository_url.rstrip('/')}/{path}"


def release_exists(pom_path: Path, repository_url: str = DEFAULT_REPOSITORY,
                   timeout_seconds: int = 30) -> tuple[str, bool]:
    coordinate, url = publication_url(pom_path, repository_url)
    request = urllib.request.Request(url, method="HEAD")
    try:
        with urllib.request.urlopen(request, timeout=timeout_seconds):
            return coordinate, True
    except urllib.error.HTTPError as error:
        if error.code == 404:
            return coordinate, False
        raise RuntimeError(
            f"Could not verify {coordinate} on Maven Central: HTTP {error.code}"
        ) from error
    except (urllib.error.URLError, TimeoutError) as error:
        raise RuntimeError(f"Could not verify {coordinate} on Maven Central: {error}") from error


def github_release_exists(
    repository: str,
    tag: str,
    api_url: str = DEFAULT_GITHUB_API,
    token: str | None = None,
    timeout_seconds: int = 30,
) -> bool:
    """Return True if GitHub Release *tag* exists in *repository*, False on 404."""
    url = f"{api_url.rstrip('/')}/repos/{repository}/releases/tags/{tag}"
    headers = {
        "Accept": "application/vnd.github+json",
        "User-Agent": "SHAFT-Engine-cd-guard",
    }
    if token:
        headers["Authorization"] = f"Bearer {token}"
    request = urllib.request.Request(url, headers=headers, method="GET")
    try:
        with urllib.request.urlopen(request, timeout=timeout_seconds):
            return True
    except urllib.error.HTTPError as error:
        if error.code == 404:
            return False
        raise RuntimeError(
            f"Could not verify GitHub Release {tag} in {repository}: HTTP {error.code}"
        ) from error
    except (urllib.error.URLError, TimeoutError) as error:
        raise RuntimeError(
            f"Could not verify GitHub Release {tag} in {repository}: {error}"
        ) from error


def _write_github_outputs(path: Path, **values: str) -> None:
    with path.open("a", encoding="utf-8") as handle:
        for key, value in values.items():
            handle.write(f"{key}={value}\n")


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser()
    parser.add_argument("--pom", type=Path, default=ROOT / "pom.xml")
    parser.add_argument("--repository-url", default=DEFAULT_REPOSITORY)
    parser.add_argument("--timeout-seconds", type=int, default=30)
    parser.add_argument(
        "--github-output",
        type=Path,
        default=None,
        help="Write an already_released=true/false line here instead of failing the "
             "build when the version is already published. Genuine lookup errors "
             "still raise and fail the step either way.",
    )
    parser.add_argument("--github-repository", default=None)
    parser.add_argument("--github-api-url", default=DEFAULT_GITHUB_API)
    args = parser.parse_args(argv)

    coordinate, exists = release_exists(
        args.pom, args.repository_url, args.timeout_seconds
    )
    if args.github_output is not None and args.github_repository:
        version = coordinate.rsplit(":", 1)[1]
        if exists:
            token = os.environ.get("GH_TOKEN") or os.environ.get("GITHUB_TOKEN")
            gh_exists = github_release_exists(
                args.github_repository,
                version,
                args.github_api_url,
                token,
                args.timeout_seconds,
            )
            if gh_exists:
                print(
                    f"::notice::Release already exists on Maven Central and GitHub: "
                    f"{coordinate}; nothing to deliver."
                )
                already_released = "true"
            else:
                print(
                    f"::notice::Maven Central already has {coordinate}, but GitHub "
                    f"Release {version} is missing; continuing verification and "
                    f"release announcement."
                )
                already_released = "false"
            central_already_released = "true"
        else:
            print(f"Maven Central version is available: {coordinate}")
            central_already_released = "false"
            already_released = "false"
        _write_github_outputs(
            args.github_output,
            central_already_released=central_already_released,
            already_released=already_released,
        )
        return 0

    if exists:
        message = f"Release already exists on Maven Central: {coordinate}"
        if args.github_output is not None:
            print(f"::notice::{message}; nothing to deliver.")
            _write_github_outputs(args.github_output, already_released="true")
            return 0
        print(message)
        return 1

    print(f"Maven Central version is available: {coordinate}")
    if args.github_output is not None:
        _write_github_outputs(args.github_output, already_released="false")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
