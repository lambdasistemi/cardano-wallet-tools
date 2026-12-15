# The commit an executable was built from, written into a copy of the built
# executable.
#
# The Haskell build never knows the commit: committing would rebuild the
# whole package. cwt carries a fixed-width slot
# (Cardano.Wallet.Tools.Wallet.Identity.commitSlot) and this overwrites the
# slot's payload, so the cached build stays untouched, the result is the same
# executable byte for byte apart from the stamp, and `cwt --version` states
# the commit.
{ pkgs }:
{
  exe,
  program,
  commit,
}:
pkgs.runCommand "${program}-stamped"
  {
    nativeBuildInputs = [
      pkgs.coreutils
      pkgs.perl
    ];
    inherit commit;
    passthru.unstamped = exe;
    meta.mainProgram = program;
  }
  ''
    mkdir -p "$out/bin"
    cp ${exe}/bin/${program} "$out/bin/${program}"
    chmod u+w "$out/bin/${program}"
    perl -0777 -i -pe '
      BEGIN {
        $commit = $ENV{commit};
        die "stamp: the commit must be 1 to 64 characters without # or NUL\n"
          if length($commit) < 1 or length($commit) > 64 or $commit =~ /[#\0]/;
        $payload = $commit . ("#" x (64 - length($commit)));
      }
      $count += s/(CWT-COMMIT-SLOT-V1:)unknown#{57}/$1$payload/g;
      END { die "stamp: expected one commit slot, found $count\n" unless $count == 1 }
    ' "$out/bin/${program}"
    # the stamp changes bytes, never the size
    [ "$(stat -c %s "$out/bin/${program}")" = "$(stat -c %s ${exe}/bin/${program})" ]
  ''
