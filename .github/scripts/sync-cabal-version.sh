#!/usr/bin/env bash
# Copy the release version from the release-please manifest into the
# `version:` field of the cabal file, as a four-component PVP version.
#
# Only the value is rewritten: the padding after `version:` is kept, so
# the file stays as cabal-fmt wrote it.
#
# usage: sync-cabal-version.sh [manifest] [cabal-file]
set -euo pipefail

manifest=${1:-.release-please-manifest.json}
cabal=${2:-cardano-wallet-tools.cabal}

semver=$(grep -o '"\."[[:space:]]*:[[:space:]]*"[^"]*"' "$manifest" | sed 's/.*:[[:space:]]*"\(.*\)"/\1/' || true)
if [[ ! $semver =~ ^[0-9]+\.[0-9]+\.[0-9]+$ ]]; then
  echo "no x.y.z version for \".\" in $manifest (got '${semver}')" >&2
  exit 1
fi
pvp="${semver}.0"

sed -i "s/^\(version:[[:space:]]*\)[^[:space:]]*/\1${pvp}/" "$cabal"

echo "Set version: ${pvp}"
