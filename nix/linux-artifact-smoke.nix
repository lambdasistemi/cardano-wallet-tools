# The smoke of the Linux release artifacts: it unpacks the AppImage, the DEB and the RPM of one artifact directory (and
# the static tarball, on a system that ships it) and runs the program of each, requiring that every invocation exits 0
# and prints what the program says of itself and what each command's help lists.
{
  pkgs,
  version,
  revision,
  # whether the artifact directory holds the static (musl) tarball
  musl ? false,
}:
let
  inherit (pkgs) lib;
  system = pkgs.stdenv.hostPlatform.system;
  checkProgram = ../.github/scripts/check-program;
in
pkgs.writeShellApplication {
  name = "linux-artifact-smoke";
  runtimeInputs = [
    pkgs.bash
    pkgs.coreutils
    pkgs.cpio
    pkgs.dpkg
    pkgs.findutils
    pkgs.gnugrep
    pkgs.gnutar
    pkgs.gzip
    pkgs.rpm
  ];
  text = ''
    if [ "$#" -ne 4 ] || [ "$1" != --artifacts-dir ] || [ "$3" != --artifact-version ]; then
      echo "usage: linux-artifact-smoke --artifacts-dir DIR --artifact-version VERSION" >&2
      exit 2
    fi
    dir="$(cd "$2" && pwd)"
    base="cwt-$4-${system}"
    banner="cwt ${version}-commit-${revision}"
    bash ${checkProgram} --self-test
    work="$(mktemp -d)"
    trap 'rm -rf "$work"' EXIT

    # The program a package puts in /bin, followed inside the extracted tree: a link into the store points where the tree is
    # not, so an absolute target is read under the root.
    resolve() {
      root="$1"
      path="$2"
      hops=0
      while [ -L "$path" ] && [ "$hops" -lt 40 ]; do
        target="$(readlink "$path")"
        case "$target" in
          /*) path="$root$target" ;;
          *) path="$(dirname "$path")/$target" ;;
        esac
        hops=$((hops + 1))
      done
      printf '%s' "$path"
    }

    check() {
      test -x "$2"
      echo "linux-artifact-smoke: $1"
      bash ${checkProgram} "$2" "$banner"
    }

    test -f "$dir/$base.AppImage"
    mkdir "$work/appimage"
    cp -L "$dir/$base.AppImage" "$work/appimage/cwt.AppImage"
    chmod +x "$work/appimage/cwt.AppImage"
    (cd "$work/appimage" && ./cwt.AppImage --appimage-extract > /dev/null)
    check AppImage "$(resolve "$work/appimage/squashfs-root" "$work/appimage/squashfs-root/entrypoint")"

    test -f "$dir/$base.deb"
    mkdir "$work/deb"
    dpkg-deb -x "$dir/$base.deb" "$work/deb"
    check DEB "$(resolve "$work/deb" "$work/deb/bin/cwt")"

    test -f "$dir/$base.rpm"
    mkdir "$work/rpm"
    (cd "$work/rpm" && rpm2cpio "$dir/$base.rpm" | cpio -idm > /dev/null 2>&1)
    check RPM "$(resolve "$work/rpm" "$work/rpm/bin/cwt")"

    ${lib.optionalString musl ''
      test -f "$dir/$base-musl.tar.gz"
      mkdir "$work/musl"
      tar -C "$work/musl" -xzf "$dir/$base-musl.tar.gz"
      check musl "$work/musl/cwt"
    ''}
    echo "linux-artifact-smoke: OK (AppImage, DEB, RPM${lib.optionalString musl ", musl"})"
  '';
}
