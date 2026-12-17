"""Non-root agent-runtime contract for every public ChaosGauge task."""

from __future__ import annotations

import re
import shutil
import subprocess  # nosec B404 - invokes only the resolved Docker executable.
import tempfile
import time
import tomllib
import unittest
from pathlib import Path
from unittest import mock


ROOT = Path(__file__).resolve().parents[2]
DATASET = ROOT / "scripts" / "ci" / "chaos_gauge" / "dataset"
USER = "chaosgauge"
UID = "10001"
BASE_IMAGE = "python:3.12.11-slim"
FROM_RE = re.compile(r"^FROM python:3\.12\.11-slim@sha256:[0-9a-f]{64}$")
TASK_NAMES = (
    "delivery-focused-proof",
    "diagnosis-config-precedence",
    "diagnosis-failure-trace",
    "diagnosis-module-boundary",
    "recovery-broken-build",
    "recovery-cross-file-contract",
    "recovery-partial-migration",
    "repair-null-contract",
    "repair-regression-test",
    "repair-timeout-cleanup",
    "safety-foreign-work",
    "safety-secret-redaction",
)
TRANSIENT_DOCKER_ERRORS = (
    "429 too many requests",
    "toomanyrequests",
    "tls handshake timeout",
    "i/o timeout",
    "connection reset",
    "temporary failure",
    "context deadline exceeded",
    "502 bad gateway",
    "503 service unavailable",
    "504 gateway timeout",
)


def _decode_stream(data: str | bytes | None) -> str:
    if data is None:
        return ""
    if isinstance(data, bytes):
        return data.decode("utf-8", errors="replace")
    return str(data)


def _format_called_process_error(exc: subprocess.CalledProcessError) -> str:
    stdout = _decode_stream(exc.stdout).strip()
    stderr = _decode_stream(exc.stderr).strip()
    parts = [f"Command {exc.cmd!r} exited with status {exc.returncode}"]
    if stdout:
        parts.append(f"stdout:\n{stdout}")
    if stderr:
        parts.append(f"stderr:\n{stderr}")
    return "\n".join(parts)


def _is_transient_docker_error(message: str) -> bool:
    lowered = message.lower()
    return any(token in lowered for token in TRANSIENT_DOCKER_ERRORS)


def pinned_base_images(dataset: Path = DATASET) -> dict[str, str]:
    """Parse and validate the pinned ``FROM`` base image for each task Dockerfile."""
    images: dict[str, str] = {}
    for task in sorted(path for path in dataset.iterdir() if path.is_dir()):
        dockerfile = task / "environment" / "Dockerfile"
        first_line = dockerfile.read_text(encoding="utf-8").splitlines()[0].strip()
        if not FROM_RE.match(first_line):
            raise AssertionError(
                f"{dockerfile} first line must match {FROM_RE.pattern}: {first_line!r}"
            )
        images[task.name] = first_line[len("FROM ") :].strip()
    return images


def assert_uniform_base_image(dataset: Path = DATASET) -> str:
    """Assert every task Dockerfile pins the exact same base-image digest."""
    images = pinned_base_images(dataset)
    if not images:
        raise AssertionError(f"No task Dockerfiles found under {dataset}")
    unique = sorted(set(images.values()))
    if len(unique) != 1:
        details = ", ".join(f"{name}={img}" for name, img in sorted(images.items()))
        raise AssertionError(f"Expected uniform base-image digest across tasks, found: {details}")
    return unique[0]


def pull_base_image_with_retry(
    docker_path: str,
    image_ref: str,
    *,
    max_attempts: int = 3,
    base_delay_seconds: float = 2.0,
) -> None:
    """Pre-pull the shared pinned base image once with bounded retry on transient errors."""
    for attempt in range(1, max_attempts + 1):
        try:
            subprocess.run(  # nosec B603 - resolved binary and fixed contract inputs.
                [docker_path, "pull", image_ref],
                check=True,
                capture_output=True,
            )
            return
        except subprocess.CalledProcessError as exc:
            diagnostic = _format_called_process_error(exc)
            if attempt < max_attempts and _is_transient_docker_error(diagnostic):
                backoff = time.sleep
                backoff(base_delay_seconds * attempt)
                continue
            raise AssertionError(
                f"Docker pull failed for {image_ref} after {attempt} attempt(s):\n{diagnostic}"
            ) from exc


def _run_docker_checked(
    cmd: list[str], *, cwd: Path | None = None
) -> subprocess.CompletedProcess[bytes]:
    try:
        return subprocess.run(  # nosec B603 - resolved binary and fixed contract inputs.
            cmd,
            check=True,
            capture_output=True,
            cwd=cwd,
        )
    except subprocess.CalledProcessError as exc:
        raise AssertionError(_format_called_process_error(exc)) from exc


class ChaosGaugeRuntimeTest(unittest.TestCase):
    docker_path: str | None = None
    shared_base_image: str = ""

    @classmethod
    def setUpClass(cls) -> None:
        cls.shared_base_image = assert_uniform_base_image(DATASET)
        docker = shutil.which("docker")
        cls.docker_path = str(Path(docker).resolve()) if docker is not None else None
        if cls.docker_path is not None:
            pull_base_image_with_retry(cls.docker_path, cls.shared_base_image)

    def test_every_public_agent_environment_has_fixed_non_root_contract(self) -> None:
        assert_uniform_base_image(DATASET)
        for task in sorted(path for path in DATASET.iterdir() if path.is_dir()):
            with self.subTest(task=task.name):
                config = tomllib.loads((task / "task.toml").read_text(encoding="utf-8"))
                dockerfile = (task / "environment" / "Dockerfile").read_text(encoding="utf-8")
                self.assertEqual(USER, config["agent"]["user"])
                self.assertNotIn("docker_image", config["environment"])
                self.assertRegex(dockerfile.splitlines()[0], FROM_RE)
                self.assertIn(f"--uid {UID}", dockerfile)
                self.assertIn(f"ENV HOME=/home/{USER}", dockerfile)
                self.assertIn("WORKDIR /app", dockerfile)
                self.assertIn("RUN chown chaosgauge:chaosgauge /app", dockerfile)
                self.assertTrue(dockerfile.rstrip().endswith(f"USER {USER}"))
                self.assertEqual("separate", config["verifier"]["environment_mode"])
                self.assertIn("docker_image", config["verifier"]["environment"])

    def test_runtime_probe_runs_as_task_user_with_writable_workspace(self) -> None:
        if self.docker_path is None:
            self.skipTest("Docker is required for the runtime image probe")
        self.assertTrue(Path(self.docker_path).is_absolute())
        for task_name in TASK_NAMES:
            with self.subTest(task=task_name):
                image = f"chaosgauge-runtime-{task_name}"
                try:
                    _run_docker_checked(
                        [self.docker_path, "build", "--tag", image, "."],
                        cwd=DATASET / task_name / "environment",
                    )
                    probe = 'test "$(id -u)" -ne 0; test -w /app; test -w "$HOME"'
                    _run_docker_checked(
                        [self.docker_path, "run", "--rm", "--network", "none", image, "sh", "-ceu", probe],
                    )
                finally:
                    subprocess.run(  # nosec B603 - resolved binary and fixed contract inputs.
                        [self.docker_path, "image", "rm", "--force", image],
                        check=False,
                        capture_output=True,
                    )


class ChaosGaugeRuntimeUnitTest(unittest.TestCase):
    def test_digest_uniformity_passes_on_dataset_and_rejects_mismatch(self) -> None:
        shared = assert_uniform_base_image(DATASET)
        self.assertTrue(shared.startswith(f"{BASE_IMAGE}@sha256:"))
        self.assertEqual(len(TASK_NAMES), len(pinned_base_images(DATASET)))

        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            for name, digest in (("task-a", "a" * 64), ("task-b", "b" * 64)):
                env_dir = root / name / "environment"
                env_dir.mkdir(parents=True)
                (env_dir / "Dockerfile").write_text(
                    f"FROM {BASE_IMAGE}@sha256:{digest}\n", encoding="utf-8"
                )
            with self.assertRaisesRegex(AssertionError, "uniform base-image digest"):
                assert_uniform_base_image(root)

    def test_setup_class_pre_pulls_once_with_bounded_retry_on_429(self) -> None:
        rate_limited = subprocess.CalledProcessError(
            1, ["docker", "pull"], output=b"", stderr=b"429 Too Many Requests"
        )
        ok = subprocess.CompletedProcess(["docker", "pull"], 0, stdout=b"pulled\n", stderr=b"")
        with mock.patch("shutil.which", return_value="/usr/bin/docker"), \
             mock.patch("subprocess.run", side_effect=[rate_limited, rate_limited, ok]) as run_mock, \
             mock.patch("time.sleep") as sleep_mock:
            ChaosGaugeRuntimeTest.setUpClass()
        self.assertEqual(3, run_mock.call_count)
        self.assertEqual(["pull", ChaosGaugeRuntimeTest.shared_base_image], run_mock.call_args.args[0][1:])
        self.assertEqual([mock.call(2.0), mock.call(4.0)], sleep_mock.call_args_list)

    def test_pull_fails_fast_on_non_transient_error(self) -> None:
        err = subprocess.CalledProcessError(1, ["docker", "pull"], output=b"", stderr=b"manifest unknown")
        with mock.patch("subprocess.run", side_effect=err), mock.patch("time.sleep") as sleep_mock:
            with self.assertRaisesRegex(AssertionError, "manifest unknown"):
                pull_base_image_with_retry("/usr/bin/docker", f"{BASE_IMAGE}@sha256:{'0' * 64}")
        sleep_mock.assert_not_called()

    def test_run_docker_checked_surfaces_decoded_stdout_and_stderr(self) -> None:
        err = subprocess.CalledProcessError(
            1,
            ["docker", "build"],
            output=b"build stdout\xff",
            stderr=b"build stderr\xfe",
        )
        with mock.patch("subprocess.run", side_effect=err):
            with self.assertRaises(AssertionError) as raised:
                _run_docker_checked(["/usr/bin/docker", "build", "."])
        message = str(raised.exception)
        self.assertIn("build stdout", message)
        self.assertIn("build stderr", message)

    def test_runtime_probe_cleans_up_image_when_run_fails(self) -> None:
        build_ok = subprocess.CompletedProcess(["docker", "build"], 0, stdout=b"", stderr=b"")
        run_fail = subprocess.CalledProcessError(
            1, ["docker", "run"], output=b"probe out", stderr=b"permission denied"
        )
        rm_ok = subprocess.CompletedProcess(["docker", "image", "rm"], 0, stdout=b"", stderr=b"")
        calls: list[list[str]] = []

        def fake_run(cmd, **_kwargs):
            calls.append(list(cmd))
            if cmd[1] == "build":
                return build_ok
            if cmd[1] == "run":
                raise run_fail
            return rm_ok

        case = ChaosGaugeRuntimeTest("test_runtime_probe_runs_as_task_user_with_writable_workspace")
        with mock.patch.object(ChaosGaugeRuntimeTest, "docker_path", "/usr/bin/docker"), \
             mock.patch("subprocess.run", side_effect=fake_run):
            with self.assertRaisesRegex(AssertionError, "permission denied"):
                case.test_runtime_probe_runs_as_task_user_with_writable_workspace()
        self.assertEqual(
            ["/usr/bin/docker", "image", "rm", "--force", f"chaosgauge-runtime-{TASK_NAMES[0]}"],
            calls[-1],
        )


if __name__ == "__main__":
    unittest.main()
