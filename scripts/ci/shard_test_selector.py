#!/usr/bin/env python3
"""
Split one Surefire ``-Dtest`` selector into deterministic shards (#6188).

Shard 1 runs every package glob (``com/shaft/test/unittests/*``); the named
classes are dealt round-robin across the remaining shards. Exclusions
(``!Class``) are applied to every shard. The union of all shards is exactly
the input selector, so sharding never adds or drops a test class. Measured on
run 36059197717: the package glob took ~260 s and the named classes ~218 s of
the 484 s single-leg test step.
"""

from __future__ import annotations

import argparse
import json
from pathlib import Path
import sys

PREFIX = "-Dtest="
DEFAULT_TIMING_WEIGHT = 5.0
DEFAULT_GLOB_WEIGHT = 120.0


def entries(selector: str) -> list[str]:
    body = selector.strip()
    if body.startswith(PREFIX):
        body = body[len(PREFIX):]
    seen: set[str] = set()
    unique: list[str] = []
    for raw in body.split(","):
        item = raw.strip()
        if item and item not in seen:
            seen.add(item)
            unique.append(item)
    return unique


def is_glob(entry: str) -> bool:
    return "*" in entry or "/" in entry


def load_timings(path: Path) -> dict[str, float]:
    raw = json.loads(path.read_text(encoding="utf-8"))
    if not isinstance(raw, dict):
        raise ValueError(f"Expected JSON object in shard timings file {path}")
    timings: dict[str, float] = {}
    for key, value in raw.items():
        if isinstance(value, (int, float)) and not isinstance(value, bool):
            timings[str(key)] = max(0.0, float(value))
    return timings


def shard_entries(
    selector: str,
    index: int,
    total: int,
    timings: dict[str, float] | None = None,
    default_weight: float = DEFAULT_TIMING_WEIGHT,
) -> list[str]:
    if total < 1 or not 1 <= index <= total:
        raise ValueError(f"shard {index} of {total} is out of range")
    items = entries(selector)
    exclusions = [entry for entry in items if entry.startswith("!")]
    positives = [entry for entry in items if not entry.startswith("!")]
    if total == 1:
        return positives + exclusions
    globs = [entry for entry in positives if is_glob(entry)]
    names = [entry for entry in positives if not is_glob(entry)]
    if timings is None:
        if index == 1:
            chosen = globs
        else:
            chosen = [name for offset, name in enumerate(names) if offset % (total - 1) == index - 2]
        return chosen + exclusions

    bins: list[list[str]] = [[] for _ in range(total)]
    loads: list[float] = [0.0 for _ in range(total)]
    if globs:
        bins[0].extend(globs)
        loads[0] += sum(timings.get(g, timings.get("__glob__", DEFAULT_GLOB_WEIGHT)) for g in globs)
    ranked = sorted(names, key=lambda n: (-timings.get(n, default_weight), n))
    for name in ranked:
        lightest = min(range(total), key=lambda s: (loads[s], s))
        bins[lightest].append(name)
        loads[lightest] += timings.get(name, default_weight)
    return bins[index - 1] + exclusions


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--index", type=int, required=True)
    parser.add_argument("--total", type=int, required=True)
    parser.add_argument("--selector", required=True)
    parser.add_argument("--timings", type=Path, default=None)
    args = parser.parse_args(argv)
    timings = load_timings(args.timings) if args.timings is not None else None
    print(",".join(shard_entries(args.selector, args.index, args.total, timings=timings)))
    return 0


if __name__ == "__main__":
    sys.exit(main())
