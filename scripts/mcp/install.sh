#!/usr/bin/env sh
# Install SHAFT Agentic Tools (MCP, CLI, and skills) into the current directory.
# Change into the target project first:
#   curl -fsSL "https://github.com/ShaftHQ/SHAFT_ENGINE/releases/latest/download/install.sh" | bash
# Set SHAFT_MCP_INSTALLER_REF=main to test unreleased installer scripts from main.
set -eu

DEFAULT_RELEASE_TAG=""

fail() {
  echo "$1" >&2
  exit 1
}

repository="${SHAFT_MCP_REPOSITORY:-ShaftHQ/SHAFT_ENGINE}"
branch="${SHAFT_MCP_INSTALLER_REF:-}"

if command -v curl >/dev/null 2>&1; then
  fetch() {
    curl -fsSL --retry 3 --retry-delay 2 -o "$1" "$2"
  }
  resolve_latest_tag() {
    effective="$(curl -fsSLI -o /dev/null -w '%{url_effective}' "https://github.com/${repository}/releases/latest")"
    tag="${effective##*/releases/tag/}"
    tag="${tag%%\?*}"
    [ -n "$tag" ] && [ "$tag" != "$effective" ] || fail "Unable to resolve latest release tag from $effective"
    printf '%s\n' "$tag"
  }
elif command -v wget >/dev/null 2>&1; then
  fetch() {
    wget -q -O "$1" "$2"
  }
  resolve_latest_tag() {
    headers="$(wget -S --spider -O /dev/null "https://github.com/${repository}/releases/latest" 2>&1 || true)"
    tag="$(printf '%s\n' "$headers" | sed -n 's|.*/releases/tag/\([^[:space:]?]*\).*|\1|p' | tail -n 1)"
    [ -n "$tag" ] || fail "Unable to resolve latest release tag."
    printf '%s\n' "$tag"
  }
else
  fail "curl or wget is required to download the SHAFT Agentic Tools installer."
fi

sha256_file() {
  path="$1"
  if command -v sha256sum >/dev/null 2>&1; then
    sha256sum "$path" | awk '{print tolower($1)}'
  elif command -v shasum >/dev/null 2>&1; then
    shasum -a 256 "$path" | awk '{print tolower($1)}'
  elif command -v openssl >/dev/null 2>&1; then
    openssl dgst -sha256 "$path" | awk '{print tolower($NF)}'
  else
    fail "sha256sum, shasum, or openssl is required for release checksum verification."
  fi
}

verify_checksum() {
  sums_file="$1"
  target_file="$2"
  target_name="$3"
  expected="$(awk -v name="$target_name" 'NF >= 2 && $2 == name { print tolower($1); exit }' "$sums_file")"
  [ -n "$expected" ] || fail "Missing checksum entry for $target_name in SHA256SUMS."
  actual="$(sha256_file "$target_file")"
  [ "$actual" = "$expected" ] || fail "Checksum verification failed for $target_name (expected $expected, got $actual)."
}

work="$(mktemp -d "${TMPDIR:-/tmp}/shaft-agentic-tools-one-liner-XXXXXX")"
cleanup() {
  rm -rf "$work"
}
trap cleanup EXIT INT TERM

script="$work/install-shaft-agentic-tools.sh"
if [ -n "${SHAFT_MCP_INSTALLER_BASE_URL:-}" ] || [ -z "$branch" ]; then
  tag="${SHAFT_MCP_RELEASE_TAG:-${DEFAULT_RELEASE_TAG}}"
  if [ -z "${SHAFT_MCP_INSTALLER_BASE_URL:-}" ] && [ -z "$tag" ]; then
    tag="$(resolve_latest_tag)"
  fi
  base_url="${SHAFT_MCP_INSTALLER_BASE_URL:-https://github.com/${repository}/releases/download/${tag}}"
  if [ -n "$tag" ]; then
    export SHAFT_MCP_RELEASE_TAG="$tag"
  fi
  echo "Installing SHAFT Agentic Tools into $(pwd) from ${repository}@${tag:-release}"
  sums="$work/SHA256SUMS"
  fetch "$sums" "${base_url}/SHA256SUMS"
  fetch "$script" "${base_url}/install-shaft-agentic-tools.sh"
  verify_checksum "$sums" "$script" "install-shaft-agentic-tools.sh"
else
  url="https://raw.githubusercontent.com/${repository}/${branch}/scripts/mcp/install-shaft-agentic-tools.sh"
  echo "Installing SHAFT Agentic Tools into $(pwd) from ${repository}@${branch}"
  fetch "$script" "$url"
fi
chmod +x "$script"
sh "$script" "$@"
