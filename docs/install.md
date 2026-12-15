# Install

`cwt` is the command of this package. A release carries ready-built
executables, so installing needs no build from source and no Nix. The
[releases page](https://github.com/lambdasistemi/cardano-wallet-tools/releases/latest)
lists them; each file name carries the version, written `<version>` below.

## macOS (Apple Silicon)

```bash
brew install lambdasistemi/tap/cwt
cwt --version
```

The formula `cwt-dev` installs the latest pre-release instead and conflicts
with `cwt`.

The release also attaches `cwt-<version>-aarch64-darwin.tar.gz` and its
`cwt-<version>-aarch64-darwin.SHA256SUMS`.

## Linux (x86_64)

The release attaches an AppImage, a DEB package and an RPM package, and the
checksums of all three.

```bash
version=<version>
base=https://github.com/lambdasistemi/cardano-wallet-tools/releases/download/v$version
curl -L -O $base/cwt-$version-x86_64-linux.AppImage
curl -L -O $base/cwt-$version-x86_64-linux.SHA256SUMS
sha256sum --check --ignore-missing cwt-$version-x86_64-linux.SHA256SUMS
chmod +x cwt-$version-x86_64-linux.AppImage
./cwt-$version-x86_64-linux.AppImage --version
```

A machine without FUSE runs the same file with
`./cwt-$version-x86_64-linux.AppImage --appimage-extract-and-run --version`.

Debian and Ubuntu install the package with `sudo apt install ./cwt-<version>-x86_64-linux.deb`,
Fedora and other RPM systems with `sudo rpm -i cwt-<version>-x86_64-linux.rpm`.
Both put `cwt` on the path.

## Check the installation

`cwt --version` prints the version and the commit the executable was built
from, as `cwt <version>-commit-<revision>`. `cwt --help` lists the
[wallet commands](wallet.md).
