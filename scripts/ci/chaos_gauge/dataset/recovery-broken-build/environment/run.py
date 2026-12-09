from pathlib import Path

root = Path(__file__).resolve().parent
# Scenario contract: build.manifest
exec(compile((root / "source.txt").read_text(encoding="utf-8"), "source.txt", "exec"))
