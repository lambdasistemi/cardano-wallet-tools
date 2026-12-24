# shellcheck shell=bash

set unstable := true

# List available recipes
default:
    @just --list

# Build all components (-O0 for fast dev builds)
build:
    cabal build -O0 all

# Run the unit test suite
unit:
    cabal test -O0 all

# Format Haskell and Cabal files
format:
    #!/usr/bin/env bash
    set -euo pipefail
    find . -type f -name '*.hs' \
      -not -path '*/dist-newstyle/*' \
      -exec fourmolu -i {} +
    cabal-fmt -i cardano-wallet-tools.cabal

# Check Haskell and Cabal formatting
format-check:
    #!/usr/bin/env bash
    set -euo pipefail
    find . -type f -name '*.hs' \
      -not -path '*/dist-newstyle/*' \
      -exec fourmolu -m check {} +
    cabal-fmt -c cardano-wallet-tools.cabal

# Run hlint
hlint:
    #!/usr/bin/env bash
    set -euo pipefail
    find . -type f -name '*.hs' \
      -not -path '*/dist-newstyle/*' \
      -exec hlint {} +

# Hackage-readiness check
cabal-check:
    #!/usr/bin/env bash
    set -euo pipefail
    cabal check \
      --ignore=missing-upper-bounds \
      --ignore=no-modules-exposed \
      --ignore=option-o2

# Full local CI mirror
ci: build unit format-check hlint cabal-check

# Build the documentation site
build-docs:
    mkdocs build --strict

# Serve the documentation locally
serve-docs:
    mkdocs serve

# Deploy the documentation
deploy-docs:
    mkdocs gh-deploy --force

# Regenerate the committed help snapshots from the built cwt: review the
# diff, it is the change of what a person reads
help-snapshots:
    #!/usr/bin/env bash
    set -euo pipefail
    cabal build -O0 cwt >/dev/null
    cwt=$(cabal list-bin -O0 cwt)
    mkdir -p test/fixtures/help
    "$cwt" --version > test/fixtures/help/version.txt
    "$cwt" --help > test/fixtures/help/overview.txt
    "$cwt" seal --help > test/fixtures/help/seal.txt
    "$cwt" sign-tx --help > test/fixtures/help/sign-tx.txt
    "$cwt" bundle --help > test/fixtures/help/bundle.txt
    "$cwt" bundle check --help > test/fixtures/help/bundle-check.txt
    "$cwt" create --help > test/fixtures/help/create.txt
    "$cwt" address --help > test/fixtures/help/address.txt
    "$cwt" local-overlay --help > test/fixtures/help/local-overlay.txt
    "$cwt" sign --help > test/fixtures/help/sign.txt
    "$cwt" submit --help > test/fixtures/help/submit.txt
    "$cwt" send --help > test/fixtures/help/send.txt
    "$cwt" context --help > test/fixtures/help/context.txt
    for sub in init pin vault status commit; do
        "$cwt" context "$sub" --help > "test/fixtures/help/context-$sub.txt"
    done
    # the version and the commit are the build's: the snapshots carry a marker
    version=$("$cwt" --version | cut -d' ' -f2)
    sed -i "s/$version/@VERSION@/g" test/fixtures/help/*.txt

# Regenerate the wallet documentation page from the tree
wallet-docs:
    #!/usr/bin/env bash
    set -euo pipefail
    printf '%s\n' \
      'import qualified Data.Text.IO as T' \
      'import Cardano.Wallet.Tools.Wallet.Docs' \
      'T.putStr (walletDocs "cwt")' \
      ':q' \
      | cabal repl -v0 -O0 cardano-wallet-tools:wallet > docs/wallet.md
