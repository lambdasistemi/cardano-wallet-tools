#!/usr/bin/env bash
# The devnet acceptance of `cwt submit` (#27).
#
# A bundle written by Singular for a wallet made by `cwt create` is checked
# and signed by `cwt` and submitted by `cwt` to Singular's development
# network, through the Koios-shaped facade its `devnet` program serves.
#
# usage: acceptance.sh CWT SINGULAR_BUNDLE_TARBALL
#
# CWT is the cwt executable. SINGULAR_BUNDLE_TARBALL is the relocatable
# bundle of Singular (its singular, open-datum and devnet programs and the
# compiled validators). Everything the run makes lives in one directory
# under ${TMPDIR:-/tmp} and is removed on exit, except what
# CWT_DEVNET_KEEP names: when it is set, the run directory is moved there
# (it must not exist) with the receipts, the transaction identities and
# the provider URL. Keys are throwaway keys of the development network
# (magic 42); no public network is ever named.
#
# The legs, each a fact the chain or a file shows:
#   control       a witness of a wallet that signs none of the bundle is
#                 refused with status 10 and no transaction lands
#   interrupted   the first transaction of the bundle is submitted alone,
#                 as a run stopped after its first transaction leaves it
#   resumed       the whole bundle is submitted: the first is found, every
#                 other is sent and confirmed, status 0
#   rerun         the whole bundle again: every transaction is found,
#                 nothing is sent, status 0
set -euo pipefail

[ "$#" -eq 2 ] || {
  echo "usage: $0 CWT SINGULAR_BUNDLE_TARBALL" >&2
  exit 2
}
cwt="$1"
tarball="$2"
magic=42

root="$(mktemp -d "${TMPDIR:-/tmp}/cwt-devnet.XXXXXX")"
work="$root/run"
mkdir -p "$work"
devnet_pgid=""

say() { echo "devnet-acceptance: $*" >&2; }
fail() {
  echo "devnet-acceptance: FAIL: $*" >&2
  exit 1
}

cleanup() {
  local code=$?
  trap - EXIT
  # the devnet runs in a process group of its own, started here; only that group is signalled
  if [ -n "$devnet_pgid" ]; then
    kill -TERM -- "-$devnet_pgid" 2>/dev/null || true
    for _ in $(seq 1 100); do
      kill -0 -- "-$devnet_pgid" 2>/dev/null || break
      sleep 0.1
    done
    kill -KILL -- "-$devnet_pgid" 2>/dev/null || true
  fi
  chmod -R u+rwx "$root" 2>/dev/null || true
  if [ -n "${CWT_DEVNET_KEEP:-}" ] && [ -d "$work/evidence" ]; then
    mkdir -p "$(dirname "$CWT_DEVNET_KEEP")"
    rm -f "$work"/*.skey "$work"/*.vault
    mv "$work" "$CWT_DEVNET_KEEP" || say "could not keep the run directory"
  fi
  rm -rf "$root"
  exit "$code"
}
trap cleanup EXIT

# --- the programs of Singular ------------------------------------------------
tar -xzf "$tarball" -C "$root"
bundle_dir="$(find "$root" -maxdepth 1 -type d -name 'singular-*' | head -n 1)"
[ -n "$bundle_dir" ] || fail "the Singular bundle holds no program directory"
devnet="$bundle_dir/bin/devnet"
open_datum="$bundle_dir/bin/open-datum"
blueprint="$bundle_dir/share/plutus.json"
for needed in "$devnet" "$open_datum" "$blueprint"; do
  [ -e "$needed" ] || fail "the Singular bundle lacks $needed"
done
mkdir -p "$work/evidence"

# --- two throwaway wallets, made by cwt ---------------------------------------
printf '%s\n' 'devnet acceptance passphrase' >"$work/passphrase"
make_wallet() { # NAME
  "$cwt" create --out "$work/$1.vault" --network-magic "$magic" \
    --passphrase-fd 3 3<"$work/passphrase"
}
alice="$(make_wallet alice)"
bob="$(make_wallet bob)"
say "alice $alice"
say "bob $bob"

# --- the development network, funded from the two public addresses ------------
(
  cd "$work"
  exec setsid env TMPDIR="$root" "$devnet" \
    --fund-address "$alice:3:2000000000" \
    --fund-address "$bob:3:2000000000" \
    >"$work/devnet.json" 2>"$work/devnet.err"
) &
devnet_pid=$!
# setsid made the devnet the leader of its own group, whose id is its pid
devnet_pgid="$devnet_pid"
for _ in $(seq 1 600); do
  if grep -q "funded $alice" "$work/devnet.err" 2>/dev/null &&
    grep -q "funded $bob" "$work/devnet.err" 2>/dev/null &&
    [ -s "$work/devnet.json" ]; then
    break
  fi
  kill -0 "$devnet_pid" 2>/dev/null || fail "the devnet stopped: $(tail -n 3 "$work/devnet.err")"
  sleep 0.5
done
[ -s "$work/devnet.json" ] || fail "the devnet printed no settings"
provider_url="$(jq -r .providerUrl "$work/devnet.json")"
network_time="$(jq -r .networkTimeDirectory "$work/devnet.json")"
[ "$(jq -r .networkMagic "$work/devnet.json")" = "$magic" ] ||
  fail "the devnet is not on network $magic"
say "provider $provider_url"
printf '%s\n' "$provider_url" >"$work/evidence/provider-url"

submit() { # LABEL BUNDLE WITNESSES -> status in $status, receipt in evidence/LABEL.json
  local label="$1" bundle="$2" witnesses="$3"
  status=0
  "$cwt" submit "$bundle" --witnesses "$witnesses" \
    --koios-url "$provider_url" --network-magic "$magic" \
    --network-time "$network_time" --confirm-timeout 300 \
    --receipt "$work/evidence/$label.json" \
    >"$work/evidence/$label.out" 2>"$work/evidence/$label.err" || status=$?
}

expect_status() { # LABEL WANTED
  [ "$status" -eq "$2" ] ||
    fail "$1: cwt submit ended with status $status, expected $2: $(tail -n 3 "$work/evidence/$1.err")"
}

# --- Singular writes the bundle for alice's address -----------------------------
sing_args=(--koios-url "$provider_url" --network-magic "$magic" --network-time "$network_time")
write_bundle() { # WALLET-ADDRESS FILE STATE
  local code=0
  "$open_datum" create --blueprint "$blueprint" "${sing_args[@]}" \
    --wallet-address "$1" --bundle "$2" --state-dir "$work/$3" \
    >"$work/$3.out" 2>"$work/$3.err" || code=$?
  # a bundle written for an external signer ends as waiting-for-signatures
  [ -s "$2" ] || fail "open-datum wrote no bundle (status $code): $(tail -n 3 "$work/$3.err")"
}
write_bundle "$alice" "$work/alice-bundle.json" alice-state
write_bundle "$bob" "$work/bob-bundle.json" bob-state
count="$(jq '.transactions | length' "$work/alice-bundle.json")"
[ "$count" -ge 2 ] || fail "Singular wrote a bundle of $count transactions; a chain needs at least two"
say "alice's bundle holds $count transactions"

# --- cwt checks and signs both offline ------------------------------------------
for who in alice bob; do
  "$cwt" bundle check "$work/$who-bundle.json" >"$work/$who-check.out" ||
    fail "cwt bundle check refused $who's bundle"
  "$cwt" sign "$work/$who-bundle.json" --signing-key-vault "$work/$who.vault" \
    --out "$work/$who-witnesses" --passphrase-fd 3 3<"$work/passphrase" \
    >"$work/$who-sign.out" 2>"$work/$who-sign.err" ||
    fail "cwt sign refused $who's bundle: $(tail -n 3 "$work/$who-sign.err")"
done
identities="$(jq -r '.transactions[].identity' "$work/alice-bundle.json")"
printf '%s\n' "$identities" >"$work/evidence/identities"
first="$(printf '%s\n' "$identities" | head -n 1)"

# --- what the legs are checked against ------------------------------------------
ids_json="$(jq -c '[.transactions[].identity]' "$work/alice-bundle.json")"
all_found="$(jq -c -n --argjson n "$count" '[range(0; $n) | "found"]')"
all_confirmed="$(jq -c -n --argjson n "$count" '[range(0; $n) | "confirmed"]')"
resumed_hows="$(jq -c -n --argjson n "$count" '["found"] + [range(1; $n) | "sent"]')"

# A receipt lists exactly these identities, in this order, with these
# outcomes and these ways of having got there.
receipt_is() { # RECEIPT IDENTITIES OUTCOMES HOWS
  jq -e --argjson ids "$2" --argjson outcomes "$3" --argjson hows "$4" '
    [.transactions[].identity] == $ids
    and [.transactions[].outcome] == $outcomes
    and [.transactions[].how] == $hows' "$1" >/dev/null
}

# What the provider itself says, whatever the receipt says: the sorted
# identities of those of IDS it confirms on the chain.
on_chain() { # IDS
  curl -fsS -X POST -H 'content-type: application/json' \
    -d "$(jq -c -n --argjson ids "$1" '{_tx_hashes: $ids}')" \
    "$provider_url/tx_status" |
    jq -c '[.[] | select((.num_confirmations // 0) > 0) | .tx_hash] | sort'
}
chain_holds() { # LABEL IDENTITIES-EXPECTED-TO-BE-THERE
  local seen
  seen="$(on_chain "$ids_json")"
  printf '%s\n' "$seen" >"$work/evidence/chain-$1.json"
  [ "$seen" = "$(jq -c 'sort' <<<"$2")" ] ||
    fail "$1: the provider confirms $seen of the bundle's identities, expected $2"
}

# The checks can fail: each is handed what it must refuse.
empty_receipt="$work/evidence/control-empty-receipt.json"
repeated_receipt="$work/evidence/control-repeated-receipt.json"
printf '%s\n' '{"transactions":[]}' >"$empty_receipt"
jq -c --argjson ids "$ids_json" '
  {transactions: [range(0; ($ids | length)) as $i
    | {identity: $ids[0], outcome: "confirmed", how: (if $i == 0 then "found" else "sent" end)}]}' \
  -n >"$repeated_receipt"
! receipt_is "$empty_receipt" "$ids_json" "$all_confirmed" "$all_found" ||
  fail "an empty receipt is taken for the bundle's"
! receipt_is "$repeated_receipt" "$ids_json" "$all_confirmed" "$resumed_hows" ||
  fail "a receipt repeating the first identity is taken for the bundle's"
[ "$(on_chain '["0000000000000000000000000000000000000000000000000000000000000000"]')" = "[]" ] ||
  fail "the provider confirms an identity nothing made"

# --- control: a witness of a wallet that signs none of the bundle ---------------
mkdir -p "$work/foreign-witnesses"
cp "$work/bob-witnesses/"*.witness "$work/foreign-witnesses/"
submit control "$work/alice-bundle.json" "$work/foreign-witnesses"
expect_status control 10
chain_holds control '[]'
say "control: refused with status 10, and nothing of the bundle is on the chain"

# --- interrupted: the first transaction alone ---------------------------------
jq '.transactions |= .[:1]' "$work/alice-bundle.json" >"$work/alice-first.json"
mkdir -p "$work/first-witnesses"
cp "$work/alice-witnesses/$first.witness" "$work/first-witnesses/"
submit interrupted "$work/alice-first.json" "$work/first-witnesses"
expect_status interrupted 0
receipt_is "$work/evidence/interrupted.json" \
  "$(jq -c '.[:1]' <<<"$ids_json")" '["confirmed"]' '["sent"]' ||
  fail "the first transaction was not sent and confirmed: $(cat "$work/evidence/interrupted.json")"
chain_holds interrupted "$(jq -c '.[:1]' <<<"$ids_json")"
say "interrupted: the first transaction is on the chain, and only it"

# --- resumed: the whole bundle ----------------------------------------------------
submit resumed "$work/alice-bundle.json" "$work/alice-witnesses"
expect_status resumed 0
receipt_is "$work/evidence/resumed.json" "$ids_json" "$all_confirmed" "$resumed_hows" ||
  fail "the whole bundle did not resume with the rest: $(cat "$work/evidence/resumed.json")"
chain_holds resumed "$ids_json"
say "resumed: the first found, the other $((count - 1)) sent, and all $count are on the chain"

# --- rerun: nothing is sent again ---------------------------------------------------
submit rerun "$work/alice-bundle.json" "$work/alice-witnesses"
expect_status rerun 0
receipt_is "$work/evidence/rerun.json" "$ids_json" "$all_confirmed" "$all_found" ||
  fail "the rerun did not find every transaction: $(cat "$work/evidence/rerun.json")"
chain_holds rerun "$ids_json"
say "rerun: every transaction found, nothing sent"

say "OK: $count transactions landed, resumed after the first, and skipped on the rerun"
