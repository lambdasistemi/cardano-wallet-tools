#!/usr/bin/env bash
# What a flake that takes this repository as an input inherits.
#
# A minimal consumer flake is written, locked, and its lock is counted: the
# nodes of Singular's tree and the nodes of type `path`. A consumer of this
# repository must inherit neither (the devnet acceptance is the only user of
# Singular, and it resolves its pin at run time). The same consumer is then
# evaluated with Nix 2.24.9, a Nix that consumers met this defect on, which
# refuses a lock holding a `path` input that is not locked.
#
# The check can fail: the same count and the same evaluation are applied to a
# consumer of the control revision, from before Singular left the inputs, and
# the check fails unless that consumer shows both defects: Singular and path
# nodes in its lock, and the refusal of Nix 2.24.9.
#
# usage: consumer-lock-check [REVISION]
#   REVISION  the revision of this repository under test (default: HEAD of the
#             repository the command runs in)
#
# Reads nix/test-pins.json for the control revision and the nixpkgs revision
# that carries Nix 2.24.9. Needs the network and a Nix daemon.
set -euo pipefail

repo=$(git rev-parse --show-toplevel)
pins="$repo/nix/test-pins.json"
pin() { jq -er --arg k "$1" '.[$k]' "$pins"; }

revision="${1:-$(git -C "$repo" rev-parse HEAD)}"
control=$(pin consumer-control)
nixpkgs_rev=$(pin nix-2-24-9-nixpkgs)

work=$(mktemp -d "${TMPDIR:-/tmp}/consumer-lock-check.XXXXXX")
trap 'rm -rf "$work"' EXIT

say() { echo "consumer-lock-check: $*"; }

# consumer NAME URL: a flake taking URL as its only input, locked
consumer() {
  local dir="$work/$1"
  mkdir -p "$dir"
  cat >"$dir/flake.nix" <<NIX
{
  inputs.cwt.url = "$2";
  outputs = { self, cwt }: {
    packages.x86_64-linux.cwt = cwt.packages.x86_64-linux.cwt;
  };
}
NIX
  # a failure here stops the check: the jq steps below read the lock
  nix flake lock "path:$dir" >&2 || return 1
  [ -s "$dir/flake.lock" ] \
    || { say "FAIL: locking the consumer of $2 wrote no flake.lock"; return 1; }
  echo "$dir"
}

# count_nodes LOCK [NODE]: total, Singular and path nodes of a consumer lock.
# Singular nodes: those reachable from an input named for Singular of any
# node, every node whose key names Singular, and every node whose locked or
# original location names Singular, wherever it sits in the lock. Path nodes:
# those locked or originally of type `path`.
count_nodes() {
  jq -c '
    .nodes as $nodes
    | def names: test("singular"; "i");
      def closure($start):
        { seen: [], todo: $start }
        | until(.todo | length == 0;
            .todo[0] as $n
            | if .seen | index($n) then .todo |= .[1:]
              else .seen += [$n]
                   | .todo = (.todo[1:]
                       + [ $nodes[$n].inputs // {} | .[]
                           | select(type == "string") ])
              end)
        | .seen;
      [ $nodes[] | (.inputs // {}) | to_entries[]
        | select((.key | names) and (.value | type == "string"))
        | .value ] as $edges
    | (closure($edges)) as $below
    | ($nodes[.root].inputs.cwt // "") as $subject
    | def where: del(.ref, .rev, .narHash, .lastModified, .revCount) | tojson;
      [ $nodes | to_entries[]
        | select(.key != $subject)
        | select((.key | names)
                 or ((.value.locked // {}) | where | names)
                 or ((.value.original // {}) | where | names))
        | .key ] as $named
    | { total: ($nodes | length),
        singular: (($below + $named) | unique | length),
        path: ([ $nodes[]
                 | select(.locked.type == "path" or .original.type == "path") ]
               | length) }' "$1"
}

# self_test: the count finds Singular and path nodes where a lock can hide
# them, and finds none in a clean lock; a count that cannot tell stops the check
self_test() {
  local dir="$work/self-test"
  mkdir -p "$dir"
  expect() { # NAME SINGULAR PATH, lock on stdin
    cat >"$dir/$1.json"
    local got
    got=$(count_nodes "$dir/$1.json" | jq -c '[.singular, .path]')
    [ "$got" = "[$2,$3]" ] \
      || { say "FAIL: self-test $1: counted $got, expected [$2,$3]"; exit 1; }
  }
  expect clean 0 0 <<'JSON'
{"nodes":{"root":{"inputs":{"cwt":"cwt"}},"cwt":{"inputs":{"nixpkgs":"nixpkgs"}},
 "nixpkgs":{"locked":{"type":"github","owner":"NixOS","repo":"nixpkgs"}}},"root":"root"}
JSON
  expect subject-branch-name 0 0 <<'JSON'
{"nodes":{"root":{"inputs":{"cwt":"cwt"}},"cwt":{"inputs":{"a":"a1"},
 "locked":{"type":"git","url":"file:///work/repo","ref":"refs/heads/fix/singular-input"}},
 "a1":{"locked":{"type":"github","owner":"x","repo":"y","ref":"singular"}}},"root":"root"}
JSON
  expect by-edge 2 0 <<'JSON'
{"nodes":{"root":{"inputs":{"cwt":"cwt"}},"cwt":{"inputs":{"singular":"s1"}},
 "s1":{"inputs":{"dep":"d1"}},"d1":{"locked":{"type":"github","owner":"x","repo":"y"}}},"root":"root"}
JSON
  expect by-owner-repo 1 0 <<'JSON'
{"nodes":{"root":{"inputs":{"cwt":"cwt"}},"cwt":{"inputs":{"a":"a1"}},
 "a1":{"locked":{"type":"github","owner":"lambdasistemi","repo":"singular"}}},"root":"root"}
JSON
  expect by-url-not-reached 1 0 <<'JSON'
{"nodes":{"root":{"inputs":{"cwt":"cwt"}},"cwt":{"inputs":{"a":"a1"}},
 "a1":{"inputs":{"b":"b1"}},
 "b1":{"locked":{"type":"git","url":"https://github.com/lambdasistemi/singular.git"}}},"root":"root"}
JSON
  expect by-key-not-reached 1 0 <<'JSON'
{"nodes":{"root":{"inputs":{"cwt":"cwt"}},"cwt":{"inputs":{"a":"a1"}},
 "a1":{"inputs":{"b":"singular_2"}},
 "singular_2":{"locked":{"type":"github","owner":"x","repo":"y"}}},"root":"root"}
JSON
  expect path-original-only 0 1 <<'JSON'
{"nodes":{"root":{"inputs":{"cwt":"cwt"}},"cwt":{"inputs":{"a":"a1"}},
 "a1":{"original":{"type":"path","path":"./"},"locked":{"type":"git"}}},"root":"root"}
JSON
  say "self-test of the count: 7 locks, all counted as expected"
}

nix_2_24_9() {
  nix shell "github:NixOS/nixpkgs/$nixpkgs_rev#nixVersions.nix_2_24" -c nix \
    --extra-experimental-features 'nix-command flakes' "$@"
}

# evaluates DIR: the drvPath of cwt under Nix 2.24.9, the lock left as it is
evaluates() {
  nix_2_24_9 eval --no-update-lock-file --raw \
    "path:$1#packages.x86_64-linux.cwt.drvPath"
}

# shallow=1: a checkout of depth 1 (the hosted one) is a shallow repository,
# which Nix fetches only when the input says it may
url_of() { echo "git+file://$repo?shallow=1&rev=$1"; }

say "nix $(nix --version)"
nix_2_24_9 --version | sed 's/^/consumer-lock-check: using /'
case "$(nix_2_24_9 --version)" in
  *2.24.9) ;;
  *) say "FAIL: the evaluating Nix is not 2.24.9"; exit 1 ;;
esac

self_test

status=0

say "consumer of the revision under test: $revision"
branch=$(consumer branch "$(url_of "$revision")")
counts=$(count_nodes "$branch/flake.lock")
say "branch counts $counts"
locked=$(jq -r '.nodes[.nodes[.root].inputs.cwt].locked.rev // "none"' "$branch/flake.lock")
[ "$locked" = "$revision" ] \
  || { say "FAIL: the consumer locked revision $locked, not the revision under test"; status=1; }
[ "$(jq .singular <<<"$counts")" -eq 0 ] \
  || { say "FAIL: the consumer lock holds Singular nodes"; status=1; }
[ "$(jq .path <<<"$counts")" -eq 0 ] \
  || { say "FAIL: the consumer lock holds path nodes"; status=1; }
if out=$(evaluates "$branch" 2>&1); then
  say "branch evaluates on Nix 2.24.9: $out"
else
  say "FAIL: the consumer does not evaluate on Nix 2.24.9"
  echo "$out" >&2
  status=1
fi

say "control consumer of the revision $control"
ctl=$(consumer control "github:lambdasistemi/cardano-wallet-tools/$control")
ctl_counts=$(count_nodes "$ctl/flake.lock")
say "control counts $ctl_counts"
[ "$(jq .singular <<<"$ctl_counts")" -gt 0 ] \
  || { say "FAIL: the control shows no Singular nodes; the check cannot fail"; status=1; }
[ "$(jq .path <<<"$ctl_counts")" -eq 5 ] \
  || { say "FAIL: the control shows $(jq .path <<<"$ctl_counts") path nodes, not 5; the check cannot fail"; status=1; }
# the defect consumers met: Nix 2.24.9 refuses the lock of the control
if out=$(evaluates "$ctl" 2>&1); then
  say "FAIL: the control evaluates on Nix 2.24.9; the check cannot fail"
  status=1
elif grep -q "lock file contains unlocked input" <<<"$out"; then
  say "control fails on Nix 2.24.9, as before the change: $(grep "lock file contains unlocked input" <<<"$out" | head -n 1)"
else
  say "FAIL: the control fails on Nix 2.24.9 for another reason"
  echo "$out" >&2
  status=1
fi

exit "$status"
