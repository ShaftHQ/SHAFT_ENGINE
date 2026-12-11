"""Case-sensitive *UnitTest.java discovery shared by PR Gate validators (#7627).

``Path.rglob("*UnitTest.java")`` follows the host filesystem's case rules, so on
Windows it also matches names like ``JunitTest.java``. Callers must keep only
paths whose final component ends with the exact ``UnitTest.java`` suffix.
"""

from __future__ import annotations

from collections.abc import Iterator
from pathlib import Path

UNIT_TEST_SUFFIX = "UnitTest.java"
TEST_SUFFIX = "Test.java"

# Explicit allowlist of non-unit *Test.java classes outside com/shaft/test/unittests/,
# junitTestPackage/, testPackage/, *E2ETest.java, and *AcceptanceTest.java (#8309).
NON_UNIT_TEST_ALLOWLIST: frozenset[str] = frozenset(
    {
        "com/shaft/api/ApiPerformanceReportTest.java",
        "com/shaft/api/RequestBuilderPerformanceTest.java",
    }
)


def iter_unit_test_sources(test_root: Path) -> Iterator[Path]:
    """Yield ``*UnitTest.java`` sources under ``test_root`` with a case-sensitive suffix."""
    for path in sorted(test_root.rglob(f"*{UNIT_TEST_SUFFIX}")):
        if path.name.endswith(UNIT_TEST_SUFFIX):
            yield path


def is_unit_test_source_name(name: str) -> bool:
    """True when ``name`` (a file name or path) has a case-sensitive UnitTest.java suffix."""
    return Path(name).name.endswith(UNIT_TEST_SUFFIX)


def is_non_unit_test_relative_path(relative: str) -> bool:
    """True when a *Test.java class under test_root is an allowlisted non-unit suite (#8309)."""
    norm = relative.replace("\\", "/")
    if norm.startswith(("junitTestPackage/", "testPackage/")) or norm in NON_UNIT_TEST_ALLOWLIST:
        return True
    stem = Path(norm).stem
    return stem.endswith(("E2ETest", "E2eTest", "AcceptanceTest"))


def iter_shardable_unit_test_sources(test_root: Path) -> Iterator[Path]:
    """Yield every *UnitTest.java and non-allowlisted *Test.java under ``test_root`` (#8309)."""
    for path in sorted(test_root.rglob(f"*{TEST_SUFFIX}")):
        if not path.name.endswith(TEST_SUFFIX):
            continue
        relative = path.relative_to(test_root).as_posix()
        if path.name.endswith(UNIT_TEST_SUFFIX) or not is_non_unit_test_relative_path(relative):
            yield path
