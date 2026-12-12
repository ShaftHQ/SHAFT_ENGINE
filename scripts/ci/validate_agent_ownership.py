#!/usr/bin/env python3
"""Validate one semantic owner for each SHAFT agent-harness duty."""

from __future__ import annotations

import json
import os
import re
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
MANIFEST = ROOT / "scripts/ci/agent_ownership.json"
TEXT_SUFFIXES = {".json", ".md", ".py", ".yml", ".yaml"}
IGNORED_PARTS = {".git", ".gradle", "build", "target"}
# Duties whose owner moved to ShaftHQ/chaosengine-harness (router, lifecycle
# dispatch, portable guard adapter, tool dispatch, cleanup policy, host
# installer, #8057) are enforced there, not here.
REQUIRED_DUTIES = {
    "repository guard policy", "repository adapter",
    "plugin manifests", "Markdown harness map", "shaft skill routing",
    "CI aggregation",
}


def _words(value: str) -> set[str]:
    words = set(re.findall(r"[a-z0-9_]+", value.casefold())) - {"a", "an", "the", "this", "file"}
    normalized = set()
    for word in words:
        if word in {"own", "owns", "owner", "ownership"}:
            normalized.add("own")
        else:
            normalized.add(word[:-1] if "_" not in word and len(word) > 4 and word.endswith("s") else word)
    return normalized


def _policy_surface(relative: str) -> bool:
    path = Path(relative)
    if len(path.parts) == 1:
        return path.suffix.casefold() == ".md" or path.suffix.casefold() == ".py"
    return path.parts[0] in {
        ".agents", ".claude", ".codex", ".github", "agent-plugins",
        "chaos-engine", "shaft-skills", "tools",
    } or path.parts[:2] in {("scripts", "agents"), ("scripts", "ci")}


class _IndexedDoc:
    __slots__ = ("raw", "_low", "_vocab", "_lines", "_lsets")

    def __init__(self, raw: str) -> None:
        self.raw, self._low, self._vocab, self._lines, self._lsets = raw, None, None, None, None

    def matches(self, psets: list[set[str]], ov: tuple[str, ...]) -> bool:
        if not psets:
            return True
        if self._low is None:
            self._low = self.raw.lower() if self.raw.isascii() else self.raw.casefold()
        low = self._low
        for tok in ov:
            if tok not in low:
                return False
        if self._vocab is None:
            self._vocab = _words(low)
        if not set(ov).issubset(self._vocab):
            return False
        if self._lsets is None:
            self._lines = low.splitlines()
            self._lsets = [_words(ln) for ln in self._lines]
        lines, lsets, n = self._lines or [], self._lsets, len(self._lines or [])
        for ps in psets:
            if ps:
                piv = max(ps, key=len)
                if not any(ps <= set().union(*lsets[st : min(n, st + 3)])
                           for i, ln in enumerate(lines) if piv in ln for st in range(max(0, i - 2), i + 1)):
                    return False
        return True


def _compile_phrases(phrases: list[object]) -> tuple[list[set[str]], tuple[str, ...]]:
    sets = [_words(str(p)) for p in phrases]
    req = set().union(*sets) if sets else set()
    return sets, tuple(sorted(req, key=len, reverse=True))


def _contains_markers(text: str, phrases: list[object]) -> bool:
    ps, ov = _compile_phrases(phrases)
    return _IndexedDoc(text).matches(ps, ov)


def _policy_texts(root: Path, manifest_path: Path) -> dict[str, str]:
    texts, rstr = {}, str(root)
    if not os.path.isdir(rstr):
        return texts
    mrel = manifest_path.resolve().relative_to(root.resolve()).as_posix() if manifest_path.exists() and manifest_path.resolve().is_relative_to(root.resolve()) else ""
    with os.scandir(rstr) as entries:
        for e in entries:
            if e.is_file() and os.path.splitext(e.name)[1].lower() in {".md", ".py"} and e.name != mrel:
                texts[e.name] = Path(e.path).read_text(encoding="utf-8", errors="ignore")
    plen = len(rstr.rstrip("/\\")) + 1
    for sub in (".agents", ".claude", ".codex", ".github", "agent-plugins", "chaos-engine", "shaft-skills", "tools", "scripts/agents", "scripts/ci"):
        sdir = os.path.join(rstr, sub)
        if os.path.isdir(sdir):
            for dp, dns, fns in os.walk(sdir):
                dns[:] = [d for d in dns if d not in IGNORED_PARTS and d != "__pycache__"]
                rdir = dp[plen:].replace("\\", "/")
                for fn in fns:
                    rel = f"{rdir}/{fn}"
                    if os.path.splitext(fn)[1].lower() in TEXT_SUFFIXES and rel != mrel:
                        try:
                            with open(f"{dp}/{fn}", encoding="utf-8", errors="ignore") as fh:
                                texts[rel] = fh.read()
                        except OSError:
                            continue
    return texts


def _manifest_errors(manifest: dict, docs: dict[str, _IndexedDoc]) -> list[str]:
    missing = REQUIRED_DUTIES - set(manifest.get("duties", {}))
    errors = ["required duties missing: " + ", ".join(sorted(missing))] if missing else []
    errors.extend(f"adapter missing: {a}" for a in sorted(set(manifest.get("adapters", []))) if a not in docs)
    return errors


def _duty_errors(duty: str, contract: dict, docs: dict[str, _IndexedDoc]) -> list[str]:
    owner = contract.get("owner", "")
    if owner not in docs:
        return [f"{duty}: owner missing: {owner}"]
    phrases = contract.get("terms") or contract.get("markers") or []
    if not phrases:
        return []
    ps, ov = _compile_phrases(phrases)
    errors = [] if docs[owner].matches(ps, ov) else [f"{duty}: owner does not contain its semantic markers: {owner}"]
    allowed = set(contract.get("allowed", []))
    errors.extend(f"{duty}: semantic owner conflict in {r}; canonical owner is {owner}"
                  for r, d in docs.items() if r != owner and r not in allowed and d.matches(ps, ov))
    return errors


def validate(root: Path = ROOT, manifest_path: Path | None = None) -> list[str]:
    manifest_path = manifest_path or root / "scripts/ci/agent_ownership.json"
    try:
        manifest = json.loads(manifest_path.read_text(encoding="utf-8"))
    except (OSError, json.JSONDecodeError) as error:
        return [f"ownership manifest unreadable: {error}"]
    docs = {r: _IndexedDoc(t) for r, t in _policy_texts(root, manifest_path).items()}
    errors = _manifest_errors(manifest, docs)
    for duty, contract in manifest.get("duties", {}).items():
        errors.extend(_duty_errors(duty, contract, docs))
    return sorted(errors)


if __name__ == "__main__":
    problems = validate()
    for problem in problems:
        print(problem)
    raise SystemExit(bool(problems))
