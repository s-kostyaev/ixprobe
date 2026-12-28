#!/usr/bin/env bash
set -euo pipefail

tag="${1:?usage: verify_packaged_assets.sh <tag> [dist_dir]}"
dist_dir="${2:-dist}"

platform="$(uname -s | tr '[:upper:]' '[:lower:]')"
arch="$(uname -m)"
case "$arch" in
  x86_64|amd64) arch="x86_64" ;;
  arm64|aarch64) arch="arm64" ;;
esac

archive="${dist_dir}/ixprobe-${tag}-${platform}-${arch}.tar.gz"
checksum="${archive}.sha256"

test -f "$archive"
test -f "$checksum"

(
  cd "$dist_dir"
  checksum_name="$(basename "$checksum")"
  if command -v sha256sum >/dev/null 2>&1; then
    sha256sum -c "$checksum_name"
  else
    shasum -a 256 -c "$checksum_name"
  fi
)

tmp="$(mktemp -d)"
trap 'rm -rf "$tmp"' EXIT
tar -xzf "$archive" -C "$tmp"
pkg="${tmp}/ixprobe-${tag}-${platform}-${arch}"
test -x "${pkg}/bin/ixprobe"
test -f "${pkg}/share/ixprobe/skills/ixprobe/SKILL.md"
"${pkg}/bin/ixprobe" about | grep -q '"ok":true'

if [[ "$platform" == "darwin" ]]; then
  if otool -L "${pkg}/bin/ixprobe" | grep -E 'homebrew|opt/local'; then
    echo "ERROR: macOS release binary must not depend on non-system dylibs" >&2
    exit 1
  fi
fi
