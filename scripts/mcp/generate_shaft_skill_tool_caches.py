#!/usr/bin/env python3
"""Backwards-compatible Tier-1 MCP/CLI cache entrypoint delegating to scripts/ci/generate_shaft_skill_tool_caches.py."""
#
#     python3 scripts/mcp/generate_shaft_skill_tool_caches.py
#     python3 scripts/mcp/generate_shaft_skill_tool_caches.py --check

from __future__ import annotations

import sys
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[2]
if str(REPO_ROOT) not in sys.path:
    sys.path.insert(0, str(REPO_ROOT))

from scripts.ci.generate_shaft_skill_tool_caches import (  # noqa: E402,F401
    CLI_FORMS,
    COLLISION_TOOLS,
    SERVICE_TOOLSETS,
    CacheError,
    main_tier1 as main,
    render_cli,
    render_mcp,
)

if __name__ == "__main__":
    raise SystemExit(main())
