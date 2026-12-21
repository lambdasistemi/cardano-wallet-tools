# Spec — 53 aarch64-linux release artifacts for cwt

Issue: https://github.com/lambdasistemi/cardano-wallet-tools/issues/53. Class:
keeps behaviour (release plumbing). Hosted CI is the gate; one review before
the push.

## Story

A signer keeps an offline ARM Linux machine (a Raspberry Pi) and installs cwt
from the release page, as x86_64 users do today.

## Requirements

- **arm-artifacts** — a release publishes aarch64-linux artifacts for cwt: an
  AppImage, a deb, an rpm and a static (musl) tarball. They are built on a
  hosted aarch64 runner (`ubuntu-24.04-arm`), following the shared linux-release
  library of `paolino/dev-assets`, as lambdasistemi/cardano-tx-tools does.
- **arm-smoke** — each aarch64 artifact is installed or unpacked on a machine
  without Nix, and `cwt --version` and one `cwt --help` page run there. This
  happens on every pull request that touches the release files, as for
  x86_64. A broken artifact fails the job.
- **existing-flows-unchanged** — the x86_64-linux and aarch64-darwin artifacts,
  their names, their checks and their publication are unchanged. A pull
  request still publishes nothing.
- **ledger-rdf-pin** — cwt pins cardano-ledger-rdf v0.6.4.0 (answer A-026: the
  pin rides this change). It is its own commit, and the unit and check gates
  pass on it.
- **docs** — docs/install.md names the aarch64-linux artifacts and how to
  install each.

## Decisions

- The aarch64 job pushes its builds to the paolino Cachix cache on a pull request,
  as the darwin release job already does on a hosted runner. It does so through
  paolino/dev-assets/setup-nix, the same action cardano-tx-tools uses.

## Out of scope

aarch64 builds of the devnet acceptance. Other architectures.
