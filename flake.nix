{
  description =
    "Wallet-side UTxO, coin, and collateral selection toolkit";
  nixConfig = {
    extra-substituters = [
      "https://cache.iog.io"
      "https://paolino.cachix.org"
    ];
    extra-trusted-public-keys = [
      "hydra.iohk.io:f/Ea+s+dFdN+3Y/G+FDgSq+a5NEWhJGzdjvKNGv0/EQ="
      "paolino.cachix.org-1:ecmgO3CXdgSWA2cHlm4srknd/cLFMLmK3i3NrzeDFaE="
    ];
  };
  inputs = {
    haskellNix = {
      url =
        "github:input-output-hk/haskell.nix/8b447d7f57d62fab9249f79bb916bc891e29b9d0";
      inputs.hackage.follows = "hackageNix";
    };
    hackageNix = {
      url =
        "github:input-output-hk/hackage.nix/b6b4aa4bd699f743238da45c7f43da5a26a822f7";
      flake = false;
    };
    nixpkgs.follows = "haskellNix/nixpkgs-unstable";
    lintNixpkgs.url =
      "github:NixOS/nixpkgs/647e5c14cbd5067f44ac86b74f014962df460840";
    flake-parts.url = "github:hercules-ci/flake-parts";
    iohkNix = {
      url =
        "github:input-output-hk/iohk-nix/f444d972c301ddd9f23eac4325ffcc8b5766eee9";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    CHaP = {
      url =
        "github:intersectmbo/cardano-haskell-packages/887d73ce434831e3a67df48e070f4f979b3ac5a6";
      flake = false;
    };
    mkdocs.url = "github:paolino/dev-assets?dir=mkdocs";
    # The packaging of the release artifacts: the Linux bundlers, and the shared
    # builders of the artifact set and of the Homebrew bundle.
    bundlers = {
      url = "github:NixOS/bundlers";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    dev-assets = {
      url =
        "github:paolino/dev-assets/03598aca12f569acb7c21556806b16887272634b";
      inputs.nixpkgs.follows = "nixpkgs";
      inputs.bundlers.follows = "bundlers";
    };
    # Test-only: the programs of Singular (its development network and the
    # bundles it writes) that the devnet acceptance app runs `cwt` against.
    # The libraries and `cwt` do not depend on it.
    singular.url =
      "github:lambdasistemi/singular/6193aa6537b46020e7b2c192c559d6c6566b15fa";
  };

  outputs = inputs@{ self, nixpkgs, lintNixpkgs, flake-parts, haskellNix
    , hackageNix, iohkNix, CHaP, mkdocs, singular, bundlers, dev-assets, ... }:
    flake-parts.lib.mkFlake { inherit inputs; } {
      systems = [ "x86_64-linux" "aarch64-linux" "aarch64-darwin" ];
      perSystem = { system, ... }:
        let
          pkgs = import nixpkgs {
            overlays = [
              iohkNix.overlays.crypto
              haskellNix.overlay
              iohkNix.overlays.haskell-nix-crypto
            ];
            inherit system;
          };
          lib = pkgs.lib;
          lintPkgs = import lintNixpkgs { inherit system; };
          indexState = "2026-02-17T10:15:41Z";
          # The ledger packages link the iohk-nix crypto libraries; the
          # haddock of the large dependencies is not built.
          fix-libs = { lib, pkgs, ... }: {
            packages.cardano-crypto-praos.components.library.pkgconfig =
              lib.mkForce [ [ pkgs.libsodium-vrf ] ];
            packages.cardano-crypto-class.components.library.pkgconfig =
              lib.mkForce
                [ [ pkgs.libsodium-vrf pkgs.secp256k1 pkgs.libblst ] ];
            packages.cardano-ledger-binary.components.library.doHaddock =
              lib.mkForce false;
            packages.plutus-core.components.library.doHaddock =
              lib.mkForce false;
            packages.plutus-ledger-api.components.library.doHaddock =
              lib.mkForce false;
            packages.plutus-tx.components.library.doHaddock =
              lib.mkForce false;
          };
          project = pkgs.haskell-nix.cabalProject' {
            name = "cardano-wallet-tools";
            src = ./.;
            compiler-nix-name = "ghc9123";
            # The test setup of the devnet acceptance is planned and built by
            # these builds only; the package itself leaves it off.
            cabalProjectLocal = ''
              package cardano-wallet-tools
                flags: +devnet-tools
            '';
            shell = {
              withHoogle = false;
              tools = {
                cabal = { index-state = indexState; };
              };
              buildInputs = [
                lintPkgs.haskellPackages.cabal-fmt
                lintPkgs.haskellPackages.fourmolu
                lintPkgs.haskellPackages.hlint
                pkgs.just
                pkgs.age
                mkdocs.packages.${system}.from-nixpkgs
              ];
            };
            modules = [
              fix-libs
              { packages.cardano-wallet-tools.flags.werror = true; }
              {
                packages.cardano-wallet-tools.components.tests.spec.build-tools =
                  [ pkgs.age ];
                # No FIDO2 example is pending or skipped: a pending or an
                # empty selection fails the check.
                packages.cardano-wallet-tools.components.tests.spec.testFlags =
                  [ "--fail-on=empty,pending" ];
              }
            ];
            inputMap = {
              "https://chap.intersectmbo.org/" = CHaP;
            };
          };
          pkg = project.hsPkgs.cardano-wallet-tools;
          components = pkg.components;
          unitTests = components.tests.spec;
          cwt = components.exes.cwt;
          fakeFido2Plugin = components.exes.cwt-fake-fido2-plugin;
          # The FIDO2 vault runs the age plugin by name from the PATH, so
          # the packaged cwt carries the real plugin as a runtime
          # dependency, after the user's own PATH.
          cwtWithPlugin = pkgs.symlinkJoin {
            name = "cwt";
            paths = [ cwtStamped ];
            nativeBuildInputs = [ pkgs.makeWrapper ];
            postBuild = ''
              wrapProgram $out/bin/cwt \
                --suffix PATH : ${lib.makeBinPath [ pkgs.age-plugin-fido2-hmac ]}
            '';
            meta.mainProgram = "cwt";
          };
          # The packaged cwt finds the real plugin with nothing else on the
          # PATH, and the unpackaged one does not (control). A recipient the
          # fake plugin made is syntactically a fido2-hmac recipient and is
          # rejected by the real plugin, so no authenticator is involved.
          pluginRuntimeCheck = pkgs.runCommand "cwt-finds-the-fido2-plugin" {
            nativeBuildInputs = [ fakeFido2Plugin ];
          } ''
            set -euo pipefail
            export HOME="$TMPDIR"
            key=5820$(printf '01%.0s' $(seq 32))
            printf '{"type":"PaymentSigningKeyShelley_ed25519","description":"","cborHex":"%s"}' "$key" > key.skey
            made=$(cwt-fake-fido2-plugin --keygen fido2-hmac probe)
            read -r recipient <<< "$made"
            probe() {
              set +e
              env -i PATH=${pkgs.coreutils}/bin "$1" vault create --fido2 \
                --signing-key key.skey --recipient "$recipient" --out "$2" 2> "$2.err"
              status=$?
              set -e
              cat "$2.err"
              test "$status" -ne 0
            }
            probe ${cwtWithPlugin}/bin/cwt packaged
            if grep -q "plugin not found" packaged.err; then
              echo "the packaged cwt did not find the real plugin"; exit 1
            fi
            probe ${cwt}/bin/cwt bare
            grep -q "plugin not found on the PATH: age-plugin-fido2-hmac" bare.err
            test ! -e packaged -a ! -e bare
            touch $out
          '';
          hostExample = components.exes.wallet-host-example;
          # test setup of the devnet acceptance, not a product program
          mintToken = components.exes.devnet-mint-token;
          # The release the manifest states, and the revision the flake
          # stands at: what `cwt --version` must say.
          release =
            (builtins.fromJSON
              (builtins.readFile ./.release-please-manifest.json)).".";
          revision = self.rev or self.dirtyRev or "unknown";
          # cwt with the commit it was built from stamped into it; the
          # build the tests run is the unstamped one
          stamp = import ./nix/stamp-commit.nix { inherit pkgs; };
          cwtStamped = stamp {
            exe = cwt;
            program = "cwt";
            commit = revision;
          };
          # Stock age is a test input: the interop examples decrypt vaults
          # with it and fail when it is missing from PATH. cwt is another:
          # the command-line specs run the executable the package builds.
          unitTestsApp = pkgs.writeShellApplication {
            name = "unit-tests";
            runtimeInputs = [ pkgs.age fakeFido2Plugin cwt hostExample ];
            text = ''exec ${unitTests}/bin/spec "$@"'';
          };
          # The devnet acceptance of `cwt submit` and `cwt send`: Singular's
          # relocatable bundle (its development network and the bundles it
          # writes), the stamped cwt, the example host and the test setup
          # that mints a token, run by one script. Linux only, as the bundle is.
          devnetAcceptance = pkgs.writeShellApplication {
            name = "devnet-acceptance";
            runtimeInputs = [
              pkgs.coreutils
              pkgs.curl
              pkgs.findutils
              pkgs.gawk
              pkgs.gnugrep
              pkgs.gnutar
              pkgs.gzip
              pkgs.jq
              pkgs.util-linux
            ];
            text = ''
              tarball=$(find ${
                singular.packages.${system}.release-bundle
              } -name '*.tar.gz' | head -n 1)
              exec bash ${./devnet/acceptance.sh} ${cwtStamped}/bin/cwt \
                ${hostExample}/bin/wallet-host-example \
                ${mintToken}/bin/devnet-mint-token "$tarball" \
                ${./test/fixtures/rules/devnet}
            '';
          };
          # The release artifacts. The release ones are named by the version of
          # the manifest; the development ones carry the revision too, so that
          # two builds of one version are not mistaken for each other.
          shortRevision = builtins.substring 0 7 revision;
          devVersion = "${release}-${shortRevision}";
          linuxRelease = artifactVersion:
            import ./nix/linux-release.nix {
              inherit pkgs bundlers dev-assets system artifactVersion;
              version = release;
              package = cwtStamped;
            };
          linuxArtifactSmoke = import ./nix/linux-artifact-smoke.nix {
            inherit pkgs revision;
            version = release;
          };
          darwinRelease = args:
            import ./nix/darwin-release.nix ({
              inherit pkgs dev-assets revision;
              version = release;
              cwt = cwtStamped;
            } // args);
          # The tag a pre-release is published under, read as data from the
          # environment of an impure build and accepted only in full shape: its
          # formula names the assets of that release.
          preReleaseTag = let
            tag = builtins.getEnv "CWT_RELEASE_TAG";
            number = "(0|[1-9][0-9]*)";
          in if builtins.match "v${number}\\.${number}\\.${number}-rc\\.${number}" tag
          != null then
            tag
          else
            throw "build darwin-pre-release-artifacts with --impure and CWT_RELEASE_TAG set to a tag v<X.Y.Z>-rc.<N>";
          onDarwin = lib.optionalAttrs (system == "aarch64-darwin");
          onLinux = lib.optionalAttrs (system == "x86_64-linux");
        in {
          packages = {
            default = components.library;
            unit-tests = unitTests;
            cwt = cwtWithPlugin;
            wallet-host-example = hostExample;
          } // onLinux {
            devnet-acceptance = devnetAcceptance;
            linux-release-artifacts = linuxRelease release;
            linux-dev-release-artifacts = linuxRelease devVersion;
          } // onDarwin {
            darwin-release-artifacts = darwinRelease { };
            darwin-dev-homebrew-artifacts = darwinRelease { development = true; };
            darwin-pre-release-artifacts = darwinRelease {
              development = true;
              releaseTag = preReleaseTag;
            };
          };
          checks = {
            unit = pkg.checks.spec;
            plugin-runtime = pluginRuntimeCheck;
            cwt-version = pkgs.runCommand "cwt-version" { } ''
              expected="cwt ${release}-commit-${revision}"
              # a failed invocation is a failed check, whatever it printed
              version=$(${cwtStamped}/bin/cwt --version) || {
                echo "cwt --version exited with a failure"
                exit 1
              }
              help=$(${cwtStamped}/bin/cwt --help) || {
                echo "cwt --help exited with a failure"
                exit 1
              }
              # the words of the line: the library pads it with a space
              set -- $version
              [ "$*" = "$expected" ] || {
                echo "--version: expected $expected, got $*"
                exit 1
              }
              set -- $(printf '%s\n' "$help" | grep "Output version information")
              [ "$*" = "Output version information: ${release}-commit-${revision}" ] || {
                echo "--help version row: got $*"
                exit 1
              }
              touch $out
            '';
          };
          apps = {
            unit-tests = {
              type = "app";
              program = "${unitTestsApp}/bin/unit-tests";
            };
            cwt = {
              type = "app";
              program = "${cwtWithPlugin}/bin/cwt";
            };
          } // onLinux {
            devnet-acceptance = {
              type = "app";
              program = "${devnetAcceptance}/bin/devnet-acceptance";
            };
            linux-artifact-smoke = {
              type = "app";
              program = "${linuxArtifactSmoke}/bin/linux-artifact-smoke";
            };
          };
          devShells.default = project.shell;
        };
    };
}
