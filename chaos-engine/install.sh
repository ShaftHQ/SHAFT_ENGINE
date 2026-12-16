#!/usr/bin/env sh
# ChaosEngine moved to https://github.com/ShaftHQ/chaos-engine.
# This shim keeps the old SHAFT one-liner working: it forwards every
# argument to the installer on chaos-engine main.
set -eu
url="https://raw.githubusercontent.com/ShaftHQ/chaos-engine/main/install.sh"
case "${1:-}" in
  https://raw.githubusercontent.com/ShaftHQ/shaft/*|https://raw.githubusercontent.com/ShaftHQ/SHAFT_ENGINE/*) shift ;;
esac
echo "ChaosEngine moved to ShaftHQ/chaos-engine; forwarding to $url" >&2
script=$(mktemp "${TMPDIR:-/tmp}/chaos-engine-install.XXXXXX")
trap 'rm -f "$script"' EXIT
curl -fsSL "$url" -o "$script"
bash "$script" "$url" "$@"
