#!/usr/bin/env python3
"""Fast (<15ms), zero-JVM, stdlib-only SHAFT retrospective helper (0 B L0 budget)."""

from __future__ import annotations

import argparse
import hashlib
import json
import os
import re
import sys
import tempfile
from contextlib import contextmanager
from datetime import datetime, timezone
from pathlib import Path
from typing import Any, Iterator

try:
    import fcntl
except ImportError:  # pragma: no cover - Windows fallback
    fcntl = None  # type: ignore[assignment]

ITEM_SCHEMA_VERSION = "shaft-retro-item-1.0"
DIGEST_SCHEMA_VERSION = "shaft-retro-digest-1.0"
MAX_DIGEST_BYTES = 4096
MAX_BRIEF_BYTES = 600
MAX_EVIDENCE_ITEMS = 5
ACTIVE_STATUSES = {"open", "in_progress"}
VALID_STATUSES = {"open", "in_progress", "resolved", "verified", "wontfix"}
SEVERITY_RANK = {"critical": 4, "high": 3, "medium": 2, "low": 1}

_AUTH_RE = re.compile(r"(?i)((?:proxy-)?authorization\s*[:=]\s*(?:bearer\s+|basic\s+)?)[^\s,;\"'\r\n]+")
_COOKIE_RE = re.compile(r"(?i)(\b(?:set-cookie|cookie)\s*[:=]\s*)[^\r\n\"']+")
_URL_CRED_RE = re.compile(r"(?i)://([^:/@\s\"']+):[^@/\s\"']+(@)")
_JSON_SECRET_RE = re.compile(
    r'(?i)("(?:password|passwd|pwd|secret|token|access[_-]?token|refresh[_-]?token|'
    r'api[_-]?key|apikey|access[_-]?key|client[_-]?secret|private[_-]?key)"\s*:\s*")[^"]*(")'
)
_ASSIGN_SECRET_RE = re.compile(
    r"(?i)(\b(?:password|passwd|pwd|secret|token|access[_-]?token|api[_-]?key|apikey|"
    r"access[_-]?key|client[_-]?secret)\s*[:=]\s*)[^\s,;&\"'<>()\[\]{}]+"
)
_PREFIX_TOKEN_RE = re.compile(
    r"\b(?:gh[pousr]_[A-Za-z0-9_]{16,}|github_pat_[A-Za-z0-9_]{20,}|sk-[A-Za-z0-9_-]{16,}|"
    r"AKIA[0-9A-Z]{16}|eyJ[A-Za-z0-9_-]{10,}\.[A-Za-z0-9_-]{10,}\.[A-Za-z0-9_-]{8,})\b"
)
_USER_HOME_RE = re.compile(r"(?:[A-Za-z]:[\\/]Users[\\/][^\\/\s\"']+|[\\/](?:Users|home)[\\/][^\\/\s\"']+)([\\/][^\s\"']*)?")
_TMP_PATH_RE = re.compile(r"(?:/private)?/(?:tmp|var/folders)/[^\s\"']+")
_UUID_RE = re.compile(r"(?i)\b[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}\b")
_HEX_RE = re.compile(r"(?i)\b0x[0-9a-f]+\b")
_NUM_RE = re.compile(r"\b\d{4,}\b")


def redact(raw: str | None) -> str:
    """Redact tokens, credentials, and machine-local user/temp paths."""
    if not raw:
        return ""
    text = _AUTH_RE.sub(r"\1[REDACTED]", raw)
    text = _COOKIE_RE.sub(r"\1[REDACTED]", text)
    text = _URL_CRED_RE.sub(r"://\1:[REDACTED]\2", text)
    text = _JSON_SECRET_RE.sub(r"\1[REDACTED]\2", text)
    text = _ASSIGN_SECRET_RE.sub(r"\1[REDACTED]", text)
    text = _PREFIX_TOKEN_RE.sub("[REDACTED]", text)
    text = _USER_HOME_RE.sub("<user-home>", text)
    text = _TMP_PATH_RE.sub("<tmp>", text)
    return text.strip()


def sanitize_rel_path(workspace: Path, raw_path: str) -> str:
    """Normalize a workspace path into a secret-free forward-slash relative path."""
    clean = raw_path.replace("\\", "/").strip()
    root_prefix = workspace.resolve().as_posix().rstrip("/") + "/"
    if clean.startswith(root_prefix):
        clean = clean[len(root_prefix) :]
    clean = redact(clean).lstrip("./")
    if clean.startswith("/") or re.match(r"^[A-Za-z]:/", clean):
        return clean.rsplit("/", 1)[-1]
    return clean


def compute_fingerprint(surface: str, cause: str, signature: str) -> tuple[str, str]:
    """Return (fingerprint_sha256_hex, RETRO-<12hex>) after secret redaction."""
    safe_surface = re.sub(r"[^a-z0-9_-]+", "-", redact(surface or "general").lower()) or "general"
    safe_cause = re.sub(r"[^a-z0-9_-]+", "-", redact(cause or "unknown").lower()) or "unknown"
    shape = redact(signature).lower()
    shape = _UUID_RE.sub("<uuid>", shape)
    shape = _HEX_RE.sub("<hex>", shape)
    shape = _NUM_RE.sub("<n>", shape)
    shape = re.sub(r"\s+", " ", shape).strip()
    fp = hashlib.sha256(f"{safe_surface}|{safe_cause}|{shape}".encode("utf-8")).hexdigest()
    return fp, f"RETRO-{fp[:12]}"


@contextmanager
def _store_lock(workspace: Path) -> Iterator[None]:
    lock_dir = workspace / ".shaft" / "state" / ".locks"
    lock_dir.mkdir(parents=True, exist_ok=True)
    lock_file = lock_dir / "retro-store.lock"
    with lock_file.open("a+", encoding="utf-8") as handle:
        if fcntl is not None:
            fcntl.flock(handle.fileno(), fcntl.LOCK_EX)
        try:
            yield
        finally:
            if fcntl is not None:
                fcntl.flock(handle.fileno(), fcntl.LOCK_UN)


def _atomic_write_json(target: Path, payload: Any, *, compact: bool = False) -> None:
    target.parent.mkdir(parents=True, exist_ok=True)
    text = (
        json.dumps(payload, separators=(",", ":"), ensure_ascii=False)
        if compact
        else json.dumps(payload, indent=2, sort_keys=True, ensure_ascii=False)
    ) + "\n"
    fd, tmp_name = tempfile.mkstemp(prefix=".shaft-retro-", suffix=".tmp", dir=str(target.parent))
    try:
        with os.fdopen(fd, "w", encoding="utf-8", newline="\n") as handle:
            handle.write(text)
            handle.flush()
            os.fsync(handle.fileno())
        os.replace(tmp_name, target)
    except Exception:
        if os.path.exists(tmp_name):
            os.unlink(tmp_name)
        raise


def _load_persistent_items(workspace: Path) -> list[dict[str, Any]]:
    items_dir = workspace / ".shaft" / "retrospectives" / "items"
    if not items_dir.is_dir():
        return []
    loaded: list[dict[str, Any]] = []
    for path in sorted(items_dir.glob("RETRO-*.json")):
        try:
            data = json.loads(path.read_text(encoding="utf-8"))
            if isinstance(data, dict) and data.get("id"):
                loaded.append(data)
        except (OSError, json.JSONDecodeError):
            # Fail-closed on corrupt file: skip rather than wiping
            continue
    return loaded


def _normalize_loaded_item(raw: dict[str, Any]) -> dict[str, Any]:
    item = dict(raw)
    if "recentRunIds" not in item and "observedRunIds" in item:
        item["recentRunIds"] = list(item.get("observedRunIds") or [])
    item.pop("observedRunIds", None)
    if "resolution" not in item:
        item["resolution"] = str(item.get("resolutionNote") or "")
    item.pop("resolutionNote", None)
    norm_ev: list[dict[str, Any]] = []
    for ev in item.get("evidence") or []:
        if isinstance(ev, dict):
            ev_copy = dict(ev)
            if "observedAt" not in ev_copy:
                ev_copy["observedAt"] = str(ev_copy.get("recordedAt") or "")
            ev_copy.pop("recordedAt", None)
            norm_ev.append(ev_copy)
    item["evidence"] = norm_ev
    return item


def _load_ephemeral_map(workspace: Path) -> dict[str, dict[str, Any]]:
    eph_path = workspace / ".shaft" / "state" / "retro" / "ephemeral.json"
    if not eph_path.is_file():
        return {}
    try:
        data = json.loads(eph_path.read_text(encoding="utf-8"))
    except (OSError, json.JSONDecodeError):
        return {}
    raw_items = data.get("items") if isinstance(data, dict) else []
    if isinstance(raw_items, dict):
        return {str(k): _normalize_loaded_item(v) for k, v in raw_items.items() if isinstance(v, dict)}
    if isinstance(raw_items, list):
        return {
            str(item["id"]): _normalize_loaded_item(item)
            for item in raw_items
            if isinstance(item, dict) and item.get("id")
        }
    return {}


def _rebuild_digest_and_patterns(workspace: Path) -> None:
    all_items = [_normalize_loaded_item(it) for it in _load_persistent_items(workspace)]
    active = [
        item
        for item in all_items
        if str(item.get("status") or "open").lower() in ACTIVE_STATUSES
        and int(item.get("strikeCount") or 0) >= 2
    ]
    active.sort(
        key=lambda it: (
            -SEVERITY_RANK.get(str(it.get("severity") or "medium").lower(), 2),
            -int(it.get("strikeCount") or 2),
            -int(it.get("recurrenceCount") or 1),
            str(it.get("id") or ""),
        )
    )
    entries = [
        {
            "id": it["id"],
            "status": it.get("status", "open"),
            "severity": it.get("severity", "medium"),
            "surface": it.get("surface", "general"),
            "causeCategory": it.get("causeCategory", "UNKNOWN"),
            "strikeCount": int(it.get("strikeCount") or 2),
            "recurrenceCount": int(it.get("recurrenceCount") or 1),
            "title": str(it.get("title") or "")[:96],
            "files": list(it.get("impactedFiles") or [])[:3],
            "tests": list(it.get("linkedTests") or [])[:2],
        }
        for it in active
    ]
    kept = list(entries)
    while True:
        digest_doc = {
            "schemaVersion": DIGEST_SCHEMA_VERSION,
            "activeCount": len(entries),
            "truncated": len(kept) < len(entries),
            "items": kept,
        }
        encoded = json.dumps(digest_doc, separators=(",", ":"), ensure_ascii=False).encode("utf-8")
        if len(encoded) <= MAX_DIGEST_BYTES or not kept:
            break
        kept.pop()
    _atomic_write_json(workspace / ".shaft" / "retrospectives" / "index.digest.json", digest_doc, compact=True)
    _sync_pattern_rules(workspace, active)


def _map_doctor_cause(raw: str) -> str:
    tok = (raw or "UNKNOWN").strip().upper().replace("-", "_").replace(" ", "_")
    mapping = {
        "TIMING": "TIMING_SYNCHRONIZATION",
        "TIMING_SYNCHRONIZATION": "TIMING_SYNCHRONIZATION",
        "SYNCHRONIZATION": "TIMING_SYNCHRONIZATION",
        "ENVIRONMENT": "ENVIRONMENT_CONFIGURATION",
        "ENVIRONMENT_CONFIGURATION": "ENVIRONMENT_CONFIGURATION",
        "CONFIGURATION": "ENVIRONMENT_CONFIGURATION",
        "INFRASTRUCTURE": "INFRASTRUCTURE",
        "LOCATOR": "LOCATOR",
        "DATA": "DATA",
        "PRODUCT": "PRODUCT",
        "TEST": "TEST",
    }
    return mapping.get(tok, "UNKNOWN")


def _build_safe_message_regex(raw_sig: str) -> str:
    cleaned = re.sub(r"\s+", " ", redact(raw_sig)).strip()
    anchor = cleaned[:64].strip() if len(cleaned) > 64 else cleaned
    if not anchor:
        anchor = "RETRO_UNSPECIFIED_SIGNATURE"
    escaped = anchor.replace("\\E", "\\E\\\\E\\Q")
    return f".*\\Q{escaped}\\E.*"


def _sync_pattern_rules(workspace: Path, active_items: list[dict[str, Any]]) -> None:
    pat_path = workspace / ".shaft" / "patterns" / "shaft-patterns.json"
    patterns_by_name: dict[str, dict[str, Any]] = {}
    passthrough: list[dict[str, Any]] = []
    if pat_path.is_file():
        try:
            existing = json.loads(pat_path.read_text(encoding="utf-8"))
        except (OSError, json.JSONDecodeError):
            return
        raw_list: list[Any] = []
        if isinstance(existing, list):
            raw_list = existing
        elif isinstance(existing, dict):
            if isinstance(existing.get("patterns"), list):
                raw_list = existing["patterns"]
            elif isinstance(existing.get("categories"), list):
                raw_list = existing["categories"]
        for entry in raw_list:
            if not isinstance(entry, dict):
                continue
            name = str(entry.get("name") or "").strip()
            if name:
                patterns_by_name[name] = dict(entry)
            else:
                passthrough.append(dict(entry))
    for item in active_items[:32]:
        sig = str(item.get("signature") or item.get("title") or "").strip()
        if not sig:
            continue
        rule_name = str(item.get("patternRuleId") or f"retro-{item['id']}").strip() or f"retro-{item['id']}"
        patterns_by_name[rule_name] = {
            "name": rule_name,
            "retroId": item["id"],
            "causeCategory": _map_doctor_cause(str(item.get("causeCategory") or "UNKNOWN")),
            "messageRegex": _build_safe_message_regex(sig),
        }
    combined = [*passthrough, *patterns_by_name.values()]
    if combined or pat_path.is_file():
        _atomic_write_json(pat_path, {"schemaVersion": "1.0", "patterns": combined})


def _matches_brief_filter(item: dict[str, Any], surface: str, files: list[str]) -> bool:
    item_surface = str(item.get("surface") or "general").lower()
    if surface and item_surface not in {surface.lower(), "general", "all"}:
        return False
    if not files:
        return True
    item_files = [str(f).lower() for f in (item.get("impactedFiles") or item.get("files") or [])]
    if not item_files:
        return bool(surface) and item_surface == surface.lower()
    lowered_needles = [f.strip().lower() for f in files if f.strip()]
    for needle in lowered_needles:
        base = needle.rsplit("/", 1)[-1]
        if any(needle in candidate or candidate.endswith(base) for candidate in item_files):
            return True
    return False


def render_brief(workspace: Path, *, surface: str = "", files: list[str] | None = None, top: int = 3) -> str:
    """Return 0-byte empty string when clean, or <= 600 B compact digest of matching active items."""
    digest_path = workspace / ".shaft" / "retrospectives" / "index.digest.json"
    candidates: list[dict[str, Any]] = []
    if digest_path.is_file():
        try:
            doc = json.loads(digest_path.read_text(encoding="utf-8"))
            candidates = [it for it in (doc.get("items") or []) if isinstance(it, dict)]
        except (OSError, json.JSONDecodeError):
            candidates = []
    else:
        candidates = [
            it
            for it in _load_persistent_items(workspace)
            if str(it.get("status") or "open").lower() in ACTIVE_STATUSES
            and int(it.get("strikeCount") or 0) >= 2
        ]
    matched = [it for it in candidates if _matches_brief_filter(it, surface, files or [])]
    if not matched:
        return ""
    lines: list[str] = []
    used = 0
    for it in matched[: max(1, top)]:
        rid = str(it.get("id") or "")
        st = str(it.get("status") or "open")
        sev = str(it.get("severity") or "medium")
        hits = int(it.get("hits") or it.get("recurrenceCount") or 1)
        surf = str(it.get("surface") or "general")
        cause = str(it.get("cause") or it.get("causeCategory") or "UNKNOWN")
        title = str(it.get("title") or "")[:72]
        line = f"{rid} [{st}|{sev}|x{hits}] {surf}/{cause}: {title}"
        addition = line if not lines else "\n" + line
        add_bytes = len(addition.encode("utf-8"))
        if used + add_bytes > MAX_BRIEF_BYTES:
            break
        lines.append(line)
        used += add_bytes
    return "\n".join(lines)


def _merge_recorded_dict(
    existing: dict[str, Any] | None,
    *,
    retro_id: str,
    fp: str,
    clean_title: str,
    clean_sig: str,
    clean_surface: str,
    clean_cause: str,
    clean_sev: str,
    clean_run: str,
    detail: str,
    test_id: str,
    clean_files: list[str],
    now: str,
    was_persistent: bool,
    force_promote: bool,
) -> tuple[dict[str, Any], bool]:
    prev = _normalize_loaded_item(existing) if existing else {}
    prev_runs = list(prev.get("recentRunIds") or [])
    is_new_run = clean_run not in prev_runs
    runs = list(dict.fromkeys([*prev_runs, clean_run]))[-10:]
    prev_distinct = int(prev.get("distinctRunsCount") or len(prev_runs))
    distinct_runs = max(len(runs), prev_distinct + (1 if is_new_run else 0)) if existing else 1
    recurrence = int(prev.get("recurrenceCount") or 0) + 1
    promote = was_persistent or force_promote or clean_sev == "critical" or distinct_runs >= 2
    prev_status = str(prev.get("status") or "open")
    next_status = "open" if prev_status in {"resolved", "verified"} else prev_status
    evidence = list(prev.get("evidence") or [])
    evidence.append({"runId": clean_run, "observedAt": now, "summary": redact(detail or clean_sig)[:240], "testId": redact(test_id)})
    merged_files = list(dict.fromkeys([*(prev.get("impactedFiles") or []), *clean_files]))
    merged_tests = list(dict.fromkeys([*(prev.get("linkedTests") or []), *([redact(test_id)] if test_id else [])]))
    item = {
        "schemaVersion": ITEM_SCHEMA_VERSION,
        "id": retro_id,
        "fingerprint": fp,
        "title": clean_title,
        "signature": clean_sig,
        "surface": clean_surface,
        "causeCategory": clean_cause,
        "severity": clean_sev,
        "status": next_status,
        "recurrenceCount": recurrence,
        "distinctRunsCount": distinct_runs,
        "strikeCount": max(2 if promote else 1, distinct_runs),
        "consecutivePasses": 0,
        "firstSeenAt": str(prev.get("firstSeenAt") or now),
        "lastSeenAt": now,
        "impactedFiles": merged_files,
        "linkedTests": merged_tests,
        "recentRunIds": runs,
        "evidence": evidence[-MAX_EVIDENCE_ITEMS:],
        "resolution": str(prev.get("resolution") or ""),
        "patternRuleId": str(prev.get("patternRuleId") or f"retro-{retro_id}") if promote else "",
        "persistent": promote,
    }
    return item, promote


def _persist_item_transition(
    workspace: Path,
    item_path: Path,
    eph_map: dict[str, dict[str, Any]],
    retro_id: str,
    item: dict[str, Any],
) -> None:
    eph_file = workspace / ".shaft" / "state" / "retro" / "ephemeral.json"
    if item.get("persistent"):
        if retro_id in eph_map:
            del eph_map[retro_id]
            _atomic_write_json(eph_file, {"schemaVersion": ITEM_SCHEMA_VERSION, "items": list(eph_map.values())})
        _atomic_write_json(item_path, item)
        _rebuild_digest_and_patterns(workspace)
    else:
        eph_map[retro_id] = item
        _atomic_write_json(eph_file, {"schemaVersion": ITEM_SCHEMA_VERSION, "items": list(eph_map.values())})


def record_item(
    workspace: Path,
    *,
    title: str,
    signature: str = "",
    surface: str = "general",
    cause: str = "UNKNOWN",
    severity: str = "medium",
    run_id: str = "",
    detail: str = "",
    test_id: str = "",
    files: list[str] | None = None,
    force_promote: bool = False,
) -> dict[str, Any]:
    """Record a redacted failure observation under the Two-Strike rule."""
    now = datetime.now(timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")
    clean_title = redact(title or signature) or "Recurring failure"
    clean_sig = redact(signature or title) or clean_title
    clean_surface = (redact(surface) or "general").lower()
    clean_cause = (redact(cause) or "UNKNOWN").upper()
    clean_sev = (redact(severity) or "medium").lower()
    clean_sev = clean_sev if clean_sev in SEVERITY_RANK else "medium"
    fp, retro_id = compute_fingerprint(clean_surface, clean_cause, clean_sig)
    clean_run = redact(run_id) or f"run-{now}"
    clean_files = [s for s in (sanitize_rel_path(workspace, f) for f in (files or [])) if s]

    with _store_lock(workspace):
        item_path = workspace / ".shaft" / "retrospectives" / "items" / f"{retro_id}.json"
        eph_map = _load_ephemeral_map(workspace)
        was_persistent = item_path.is_file()
        existing = json.loads(item_path.read_text(encoding="utf-8")) if was_persistent else eph_map.get(retro_id)
        item, promote = _merge_recorded_dict(
            existing,
            retro_id=retro_id,
            fp=fp,
            clean_title=clean_title,
            clean_sig=clean_sig,
            clean_surface=clean_surface,
            clean_cause=clean_cause,
            clean_sev=clean_sev,
            clean_run=clean_run,
            detail=detail,
            test_id=test_id,
            clean_files=clean_files,
            now=now,
            was_persistent=was_persistent,
            force_promote=force_promote,
        )
        _persist_item_transition(workspace, item_path, eph_map, retro_id, item)
        return {"status": "ok", "promotedThisCall": promote and not was_persistent, "item": item}


def update_item(workspace: Path, retro_id: str, *, action: str, note: str = "") -> dict[str, Any]:
    """Resolve or promote an existing retrospective item."""
    now = datetime.now(timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")
    with _store_lock(workspace):
        item_path = workspace / ".shaft" / "retrospectives" / "items" / f"{retro_id}.json"
        eph_map = _load_ephemeral_map(workspace)
        was_persistent = item_path.is_file()
        raw_item = json.loads(item_path.read_text(encoding="utf-8")) if was_persistent else eph_map.get(retro_id)
        if not raw_item:
            return {"status": "error", "message": f"Retrospective item not found: {retro_id}"}
        item = _normalize_loaded_item(raw_item)
        if action == "promote":
            item["persistent"] = True
            item["strikeCount"] = max(2, int(item.get("strikeCount") or 1))
            item["patternRuleId"] = str(item.get("patternRuleId") or f"retro-{retro_id}")
        elif action in VALID_STATUSES:
            item["status"] = action
        elif action == "resolve":
            item["status"] = "resolved"
        if note:
            item["resolution"] = redact(note)
        item["lastSeenAt"] = now
        _persist_item_transition(workspace, item_path, eph_map, retro_id, item)
        return {"status": "ok", "promotedThisCall": bool(item.get("persistent")) and not was_persistent, "item": item}


def _list_items(workspace: Path, status: str, surface: str, include_ephemeral: bool) -> list[dict[str, Any]]:
    items = _load_persistent_items(workspace)
    if include_ephemeral:
        items.extend(_load_ephemeral_map(workspace).values())
    st_filter = status.strip().lower()
    surf_filter = surface.strip().lower()
    out: list[dict[str, Any]] = []
    for it in items:
        it_st = str(it.get("status") or "open").lower()
        status_ok = st_filter == "all" or (st_filter == "active" and it_st in ACTIVE_STATUSES) or it_st == st_filter
        surf_ok = not surf_filter or str(it.get("surface") or "").lower() == surf_filter
        if status_ok and surf_ok:
            out.append(it)
    return out


def _build_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(description=__doc__)
    sub = parser.add_subparsers(dest="cmd", required=True)

    p_brief = sub.add_parser("brief")
    p_brief.add_argument("--workspace", type=Path, default=Path.cwd())
    p_brief.add_argument("--surface", default="")
    p_brief.add_argument("--files", default="")
    p_brief.add_argument("--top", type=int, default=3)

    p_list = sub.add_parser("list")
    p_list.add_argument("--workspace", type=Path, default=Path.cwd())
    p_list.add_argument("--status", default="active")
    p_list.add_argument("--surface", default="")
    p_list.add_argument("--include-ephemeral", action="store_true")
    p_list.add_argument("--json", action="store_true")

    p_rec = sub.add_parser("record")
    p_rec.add_argument("--workspace", type=Path, default=Path.cwd())
    p_rec.add_argument("--title", required=True)
    p_rec.add_argument("--signature", default="")
    p_rec.add_argument("--surface", default="general")
    p_rec.add_argument("--cause", default="UNKNOWN")
    p_rec.add_argument("--severity", default="medium")
    p_rec.add_argument("--run-id", default="")
    p_rec.add_argument("--detail", default="")
    p_rec.add_argument("--test-id", default="")
    p_rec.add_argument("--files", default="")
    p_rec.add_argument("--promote", action="store_true")

    for act in ("resolve", "promote"):
        p_up = sub.add_parser(act)
        p_up.add_argument("id")
        p_up.add_argument("--workspace", type=Path, default=Path.cwd())
        p_up.add_argument("--note", default="")
    return parser


def _run_list_cmd(ws: Path, args: argparse.Namespace) -> int:
    filtered = _list_items(ws, args.status, args.surface, bool(args.include_ephemeral))
    if args.json:
        print(json.dumps({"items": filtered, "matchCount": len(filtered)}))
    else:
        for it in filtered:
            print(f"{it['id']} [{it['status']}|{it['severity']}|x{it['recurrenceCount']}] {it['surface']}/{it['causeCategory']}: {it['title']}")
    return 0


def main(argv: list[str] | None = None) -> int:
    args = _build_parser().parse_args(argv)
    ws = args.workspace.resolve()
    if args.cmd == "brief":
        file_list = [f.strip() for f in args.files.split(",") if f.strip()]
        text = render_brief(ws, surface=args.surface, files=file_list, top=args.top)
        if text:
            sys.stdout.write(text)
        return 0
    if args.cmd == "list":
        return _run_list_cmd(ws, args)
    if args.cmd == "record":
        file_list = [f.strip() for f in args.files.split(",") if f.strip()]
        res = record_item(
            ws,
            title=args.title,
            signature=args.signature,
            surface=args.surface,
            cause=args.cause,
            severity=args.severity,
            run_id=args.run_id,
            detail=args.detail,
            test_id=args.test_id,
            files=file_list,
            force_promote=bool(args.promote),
        )
        print(json.dumps(res))
        return 0
    res = update_item(ws, args.id, action=args.cmd, note=args.note)
    if res.get("status") != "ok":
        print(res.get("message", "error"), file=sys.stderr)
        return 1
    print(json.dumps(res))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
