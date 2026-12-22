#!/bin/sh
# Builds release/liston-mcp-linux-x86_64.tar.gz: one static program that runs on
# any x86_64 Linux. Needs Docker. Two volumes keep later builds incremental.
set -eu
cd "$(dirname "$0")/.."
mkdir -p release
docker run --rm \
  -v "$PWD:/src:ro" -v "$PWD/release:/out" \
  -v liston-release-cabal:/cabal -v liston-release-build:/build \
  -e CABAL_DIR=/cabal -e OWNER="$(stat -c %u:%g .)" -w /src \
  haskell:9.6.6-slim-bullseye sh -euc '
    [ -d /cabal/packages/hackage.haskell.org ] || (cd / && cabal update)
    options="--builddir=/build --enable-executable-static -j${JOBS:-3}"
    cabal build exe:liston-mcp $options
    cp "$(cabal list-bin exe:liston-mcp $options)" /build/liston-mcp
    strip /build/liston-mcp
    if ldd /build/liston-mcp >/dev/null 2>&1; then echo "The program is not static." >&2; exit 1; fi
    archive=liston-mcp-linux-x86_64.tar.gz
    tar -C /build --owner=0 --group=0 -czf "/out/$archive" liston-mcp
    cd /out && sha256sum "$archive" > "$archive.sha256" && chown "$OWNER" "$archive" "$archive.sha256"'
ls -l release
