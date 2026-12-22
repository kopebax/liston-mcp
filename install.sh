#!/bin/sh
# Installs Liston for the current user and adds it to Claude Code.
#
#   curl -fsSL https://raw.githubusercontent.com/kopebax/liston-mcp/main/install.sh | sh
#   ./install.sh               the latest release
#   ./install.sh FILE.tar.gz   an archive made by scripts/build-release.sh
#
# LISTON_BIN_DIR overrides the target directory, ~/.local/bin.
set -eu

repo=kopebax/liston-mcp
target=${LISTON_BIN_DIR:-$HOME/.local/bin}

fail() { echo "Liston: $*" >&2; exit 1; }

# A function, so that an interrupted download of this script runs nothing.
main() {
case "$(uname -s)-$(uname -m)" in
  Linux-x86_64) asset=liston-mcp-linux-x86_64.tar.gz ;;
  *) fail "there is no ready-made program for $(uname -s) $(uname -m). Build it from source, see README.md." ;;
esac
command -v claude >/dev/null 2>&1 || fail "Claude Code was not found on the PATH. Install it first."

work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

if [ $# -gt 0 ]; then
  cp "$1" "$work/$asset"
  cp "$1.sha256" "$work/$asset.sha256" || fail "$1.sha256 is missing."
else
  echo "Downloading Liston…"
  url=https://github.com/$repo/releases/latest/download
  if ! { curl -fsSL "$url/$asset" -o "$work/$asset" && curl -fsSL "$url/$asset.sha256" -o "$work/$asset.sha256"; } 2>/dev/null; then
    # A private repository needs an authenticated GitHub CLI.
    command -v gh >/dev/null 2>&1 || fail "the download failed. If the repository is private, install the GitHub CLI and run: gh auth login"
    gh release download -R "$repo" -p "$asset" -p "$asset.sha256" -D "$work" --clobber </dev/null || fail "the download failed."
  fi
fi

expected=$(cut -d ' ' -f 1 "$work/$asset.sha256")
actual=$(sha256sum "$work/$asset" | cut -d ' ' -f 1)
[ -n "$expected" ] && [ "$expected" = "$actual" ] || fail "the checksum does not match; nothing was installed."

tar -xzf "$work/$asset" -C "$work" liston-mcp
mkdir -p "$target"
# Rename within one file system, so that running sessions keep the old program.
cp "$work/liston-mcp" "$target/.liston-mcp.new"
chmod 755 "$target/.liston-mcp.new"
mv -f "$target/.liston-mcp.new" "$target/liston-mcp"

"$target/liston-mcp" install
}

main "$@"
