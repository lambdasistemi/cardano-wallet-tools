# The macOS release of cwt for Apple Silicon: a tarball that Homebrew unpacks, the formula that installs it, and the
# checksum files. The shared Homebrew bundle builder copies the executable with the libraries it loads from the Nix store
# and points it at them, so nothing in the tarball is read from a store: Homebrew has none.
{
  pkgs,
  dev-assets,
  # The released version, from the release-please manifest.
  version,
  # The commit the program is stamped with, as `cwt --version` prints it.
  revision,
  # cwt with its commit stamped in.
  cwt,
  # false: the release of `version`; true: a development build of the same version, for the `cwt-dev` formula.
  development ? false,
  # The release whose assets the formula names. A development build that is not published names none, and the
  # pre-release is built with the tag it is published under.
  releaseTag ? "v${version}-dev",
}:
let
  inherit (pkgs) lib;
  system = pkgs.stdenv.hostPlatform.system;
  commit = builtins.substring 0 7 revision;
  artifactVersion = if development then "${version}-${commit}" else version;
  banner = "cwt ${version}-commit-${revision}";

  mkBundle = dev-assets.lib.mkDarwinHomebrewBundle { inherit pkgs; };

  artifacts = mkBundle (
    {
      pname = "cwt";
      inherit version artifactVersion;
      owner = "lambdasistemi";
      repo = "cardano-wallet-tools";
      desc = "Cardano wallet operator: keep a signing key in an age vault, check, sign and submit transactions";
      formulaClass = "Cwt";
      executables = {
        inherit cwt;
      };
      executableNames = [ "cwt" ];
      smokeCommands = [
        ''set -- $(cwt --version); test "$*" = "${banner}"''
        "cwt --help >/dev/null"
        "cwt bundle check --help >/dev/null"
        "cwt send --help >/dev/null"
      ];
      formulaTest = ''
        assert_match "${banner}", shell_output("#{bin}/cwt --version")
        system "#{bin}/cwt", "--help"
        system "#{bin}/cwt", "bundle", "check", "--help"
        system "#{bin}/cwt", "send", "--help"
      '';
    }
    // lib.optionalAttrs development {
      inherit releaseTag;
      formulaName = "cwt-dev";
      formulaClass = "CwtDev";
      formulaExtraLines = "\n  conflicts_with \"cwt\", because: \"both install the command cwt\"";
    }
  );
in
# One checksum file per platform, named by what it lists, so that the files of two platforms attached to one release do
# not collide; the helper's own SHA256SUMS stays for the tools that read that name.
pkgs.runCommand "cwt-${artifactVersion}-${system}-artifacts" { passthru = artifacts.passthru; } ''
  cp -r ${artifacts} $out
  chmod -R u+w $out
  cp $out/SHA256SUMS $out/cwt-${artifactVersion}-${system}.SHA256SUMS
''
