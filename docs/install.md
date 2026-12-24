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

## Linux (x86_64 and aarch64)

The release attaches an AppImage, a DEB package and an RPM package for each of
the two architectures, and the checksums of the three. Written `<arch>` below,
the architecture is `x86_64` for a PC and a server, `aarch64` for an ARM
machine such as a Raspberry Pi (`uname -m` says which).

```bash
version=<version>
arch=<arch>
base=https://github.com/lambdasistemi/cardano-wallet-tools/releases/download/v$version
curl -L -O $base/cwt-$version-$arch-linux.AppImage
curl -L -O $base/cwt-$version-$arch-linux.SHA256SUMS
sha256sum --check --ignore-missing cwt-$version-$arch-linux.SHA256SUMS
chmod +x cwt-$version-$arch-linux.AppImage
./cwt-$version-$arch-linux.AppImage --version
```

A machine without FUSE runs the same file with
`./cwt-$version-$arch-linux.AppImage --appimage-extract-and-run --version`.

Debian and Ubuntu install the package with `sudo apt install ./cwt-<version>-<arch>-linux.deb`,
Fedora and other RPM systems with `sudo rpm -U cwt-<version>-<arch>-linux.rpm`; the same commands upgrade an installed
package. Both put the program and what it needs under `/opt/cwt`, writable by root alone, and `cwt` on the path.

The installed package is named `cwt-stamped`. Remove it with `sudo dpkg -r cwt-stamped` or `sudo rpm -e cwt-stamped`.

On a machine that has Nix and the package of release 0.14.0 or earlier, the installation stops before it changes
anything and prints the commands to run first.

### Static executable (aarch64)

The aarch64 release also attaches `cwt-<version>-aarch64-linux-musl.tar.gz`,
which holds one statically linked `cwt` that needs no library of the system,
for a machine where none of the packages above fits. The checksums of the
`cwt-<version>-aarch64-linux.SHA256SUMS` file cover it.

```bash
tar -xzf cwt-$version-aarch64-linux-musl.tar.gz
./cwt --version
```

## Check the installation

`cwt --version` prints the version and the commit the executable was built
from, as `cwt <version>-commit-<revision>`. `cwt --help` lists the
[wallet commands](wallet.md).
