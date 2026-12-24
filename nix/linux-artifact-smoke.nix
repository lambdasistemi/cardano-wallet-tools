# The smoke of the Linux release artifacts: it unpacks the AppImage, the DEB and the RPM of one artifact directory (and
# the static tarball, on a system that ships it). It runs the program of the AppImage and of the tarball, requiring that
# every invocation exits 0 and prints what the program says of itself and what each command's help lists. The program of
# a DEB or an RPM runs only installed, its libraries being under /opt (the install jobs install and run it): here
# /usr/bin/cwt must lead to an executable inside the package.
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

    # A link followed inside the extracted tree: an absolute target points where the tree is not, so it is read under the
    # root.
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

    # leads_into FORMAT ROOT: /usr/bin/cwt of the extracted package is a program the package brings under /opt
    leads_into() {
      program="$(resolve "$2" "$2/usr/bin/cwt")"
      case "$program" in
        "$2"/opt/*) ;;
        *)
          echo "linux-artifact-smoke: the $1's /usr/bin/cwt leads to no program of the package: $program" >&2
          exit 1
          ;;
      esac
      test -f "$program"
      test -x "$program"
      echo "linux-artifact-smoke: $1: /usr/bin/cwt leads to a program under /opt"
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
    leads_into DEB "$work/deb"

    test -f "$dir/$base.rpm"
    mkdir "$work/rpm"
    (cd "$work/rpm" && rpm2cpio "$dir/$base.rpm" | cpio -idm > /dev/null 2>&1)
    leads_into RPM "$work/rpm"

    ${lib.optionalString musl ''
      test -f "$dir/$base-musl.tar.gz"
      mkdir "$work/musl"
      tar -C "$work/musl" -xzf "$dir/$base-musl.tar.gz"
      check musl "$work/musl/cwt"
    ''}
    echo "linux-artifact-smoke: OK (AppImage, DEB, RPM${lib.optionalString musl ", musl"})"
  '';
}
