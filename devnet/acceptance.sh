#!/usr/bin/env bash
# The devnet acceptance of `cwt submit` (#27).
#
# A bundle written by Singular for a wallet made by `cwt create` is checked
# and signed by `cwt` and submitted by `cwt` to Singular's development
# network, through the Koios-shaped facade its `devnet` program serves.
#
# usage: acceptance.sh CWT HOST MINT SEED SINGULAR_BUNDLE_TARBALL RULES
#
# CWT is the cwt executable. HOST is wallet-host-example, a program that
# mounts the wallet tree under `wallet`. MINT is the test setup that makes a
# native token for a throwaway wallet (devnet/mint-token.hs; test tooling, not
# a product command). SEED is the test setup that puts an output carrying
# a reference script or a datum, and a plain one, at a throwaway wallet
# (devnet/SeedOutputs.hs). SINGULAR_BUNDLE_TARBALL is the relocatable
# bundle of Singular (its singular, open-datum and devnet programs and the
# compiled validators). RULES is the directory of the rule set packages of the
# devnet (test/fixtures/rules/devnet). Everything the run makes lives in one directory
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
#   send          a throwaway wallet pays: ada to one address, ada and a
#                 native token to two addresses, each through cwt and
#                 through the mounted tree of the host, the outputs read
#                 back from the chain; a payment the wallet cannot cover is
#                 refused with status 27 and moves nothing; the bundle that
#                 send writes for an external signer is completed by cwt sign
#                 and cwt submit
#   reference scripts and datums
#                 a wallet address that holds a large output carrying a native
#                 or a Plutus reference script, or an inline datum, or a datum
#                 hash, and a smaller plain output: a payment the plain output
#                 covers is paid from it only, the recipient gets exactly what
#                 was asked and the wallet loses that and a fee; a payment only
#                 the large output could cover is refused with status 27 and
#                 moves nothing; the same at an address of plain outputs only is
#                 the control; an output holding a token is spent for a payment
#                 only it covers, and the change returns the token. The
#                 judgements are handed what they must refuse before the leg runs
#   rule refusal  a rule set package that reads the resolved value of the
#                 inputs, its identity pinned, refuses that version 2 bundle
#                 (check 22, sign 25, no witness, the passphrase never read); a
#                 conforming package, its identity pinned, passes it and signs;
#                 the conforming package under a wrong pinned identity is
#                 refused by sign (25), naming both identities, with no
#                 witness and the passphrase unread
set -euo pipefail

[ "$#" -eq 6 ] || {
  echo "usage: $0 CWT HOST MINT SEED SINGULAR_BUNDLE_TARBALL RULES" >&2
  exit 2
}
cwt="$1"
host="$2"
mint="$3"
seed="$4"
tarball="$5"
rules_dir="$6"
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
carol="$(make_wallet carol)"
dave="$(make_wallet dave)"
erin="$(make_wallet erin)"
say "alice $alice"
say "bob $bob"
say "carol $carol (pays), dave $dave and erin $erin (are paid)"

# --- the development network, funded from the two public addresses ------------
(
  cd "$work"
  exec setsid env TMPDIR="$root" "$devnet" \
    --fund-address "$alice:3:2000000000" \
    --fund-address "$bob:3:2000000000" \
    --fund-address "$carol:3:2000000000" \
    >"$work/devnet.json" 2>"$work/devnet.err"
) &
devnet_pid=$!
# setsid made the devnet the leader of its own group, whose id is its pid
devnet_pgid="$devnet_pid"
for _ in $(seq 1 600); do
  if grep -q "funded $alice" "$work/devnet.err" 2>/dev/null &&
    grep -q "funded $bob" "$work/devnet.err" 2>/dev/null &&
    grep -q "funded $carol" "$work/devnet.err" 2>/dev/null &&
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


# --- send: a throwaway wallet pays --------------------------------------------
# What a leg shows is read back from the chain through the provider, never
# from what the command printed: the outputs a transaction made at an address.
chain() { # ADDRESS -> the unspent outputs the provider holds there
  curl -fsS -X POST -H 'content-type: application/json' \
    -d "$(jq -c -n --arg a "$1" '{_addresses: [$a], _extended: true}')" \
    "$provider_url/address_utxos"
}
lovelace_to() { # ADDRESS TXID -> lovelace of the outputs TXID made at ADDRESS
  chain "$1" | jq -r --arg tx "$2" \
    '[.[] | select(.tx_hash == $tx) | (.value | tonumber)] | add // 0'
}
tokens_to() { # ADDRESS TXID POLICY NAME -> quantity of the token TXID made at ADDRESS
  chain "$1" | jq -r --arg tx "$2" --arg p "$3" --arg n "$4" \
    '[.[] | select(.tx_hash == $tx) | .asset_list[]? | select(.policy_id == $p and .asset_name == $n) | (.quantity | tonumber)] | add // 0'
}

# The readings can fail: a transaction nobody made and a token nobody holds read as nothing.
nothing="0000000000000000000000000000000000000000000000000000000000000000"
[ "$(lovelace_to "$dave" "$nothing")" = "0" ] ||
  fail "the provider shows an output of a transaction nobody made"
[ "$(tokens_to "$dave" "$nothing" "$nothing" 00)" = "0" ] ||
  fail "the provider shows a token nobody holds"

send_args=(--koios-url "$provider_url" --network-magic "$magic"
  --network-time "$network_time" --confirm-timeout 300)
carol_signer=(--signing-key-vault "$work/carol.vault" --passphrase-fd 3)

run() { # LABEL COMMAND... -> $status; output in evidence/LABEL.out and .err
  local label="$1"
  shift
  status=0
  "$@" >"$work/evidence/$label.out" 2>"$work/evidence/$label.err" \
    3<"$work/passphrase" || status=$?
}
expect_sent() { # LABEL -> the transaction id the command printed
  [ "$status" -eq 0 ] ||
    fail "$1: ended with status $status: $(tail -n 3 "$work/evidence/$1.err")"
  local txid
  txid="$(cat "$work/evidence/$1.out")"
  [[ "$txid" =~ ^[0-9a-f]{64}$ ]] || fail "$1: printed $txid, not a transaction id"
  printf '%s\n' "$txid"
}

# Every recipient of a payment is checked for everything it was asked to
# receive: its ada, and each token of the payment, with the tokens it was not
# asked for at nothing. A recipient paid less, or paid something else, fails.
expect_paid() { # LABEL ADDRESS TXID LOVELACE POLICY NAME TOKENS
  local label="$1" address="$2" txid="$3" lovelace="$4" policy="$5" name="$6" tokens="$7"
  [ "$(lovelace_to "$address" "$txid")" = "$lovelace" ] ||
    fail "$label: $address holds $(lovelace_to "$address" "$txid") lovelace of $txid, expected $lovelace"
  [ "$(tokens_to "$address" "$txid" "$policy" "$name")" = "$tokens" ] ||
    fail "$label: $address holds $(tokens_to "$address" "$txid" "$policy" "$name") of the token in $txid, expected $tokens"
}
no_token="0000000000000000000000000000000000000000000000000000000000000000"

# ada to one address, through cwt and through the host's mounted tree
run send-ada "$cwt" send "${carol_signer[@]}" "${send_args[@]}" --yes \
  --to "$dave 5 ada"
txid="$(expect_sent send-ada)"
expect_paid send-ada "$dave" "$txid" 5000000 "$no_token" 00 0
say "send: 5 ada to one address through cwt, on the chain"

run send-ada-host "$host" wallet send "${carol_signer[@]}" "${send_args[@]}" --yes \
  --to "$dave 6 ada"
txid="$(expect_sent send-ada-host)"
expect_paid send-ada-host "$dave" "$txid" 6000000 "$no_token" 00 0
say "send: 6 ada to one address through the mounted tree, on the chain"

# a wallet that holds a native token: test setup, then sign and submit of one bundle
# with no option: sign writes the witness beside the bundle and submit finds it there (#98)
asset_name="6d696e74"
carol_input="$(chain "$carol" | jq -r 'sort_by(.value | tonumber) | reverse | .[0] | "\(.tx_hash)#\(.tx_index)"')"
carol_lovelace="$(chain "$carol" | jq -r 'sort_by(.value | tonumber) | reverse | .[0].value | tonumber')"
policy="$("$mint" --address "$carol" --tx-in "$carol_input" --lovelace "$carol_lovelace" \
  --asset-name "$asset_name" --quantity 1000 --network-magic "$magic" \
  --out "$work/mint-bundle.json")"
[[ "$policy" =~ ^[0-9a-f]{56}$ ]] || fail "the mint setup printed $policy, not a policy id"
"$cwt" sign "$work/mint-bundle.json" "${carol_signer[@]}" \
  3<"$work/passphrase" >/dev/null 2>"$work/evidence/mint-sign.err" ||
  fail "cwt sign refused the mint bundle: $(tail -n 3 "$work/evidence/mint-sign.err")"
"$cwt" submit "$work/mint-bundle.json" \
  "${send_args[@]}" >"$work/evidence/mint.out" 2>"$work/evidence/mint.err" ||
  fail "cwt submit refused the mint bundle: $(tail -n 3 "$work/evidence/mint.err")"
mint_id="$(jq -r '.transactions[0].identity' "$work/mint-bundle.json")"
# the whole line: the exact path, nothing before or after it
grep -qxF "cwt: witness file: $work/$mint_id.witness" "$work/evidence/mint.err" ||
  fail "cwt submit did not name the witness file it used: $(tail -n 3 "$work/evidence/mint.err")"
[ "$(tokens_to "$carol" "$mint_id" "$policy" "$asset_name")" = "1000" ] ||
  fail "the wallet does not hold the token it minted"
say "send: the wallet holds 1000 of a native token"

# ada and a native token to two addresses, through cwt and through the host
run send-token "$cwt" send "${carol_signer[@]}" "${send_args[@]}" --yes \
  --to "$dave 5 ada + 3 $policy.$asset_name" --to "$erin 4 ada"
txid="$(expect_sent send-token)"
expect_paid send-token "$dave" "$txid" 5000000 "$policy" "$asset_name" 3
expect_paid send-token "$erin" "$txid" 4000000 "$policy" "$asset_name" 0
say "send: ada and a token to two addresses through cwt, on the chain"

run send-token-host "$host" wallet send "${carol_signer[@]}" "${send_args[@]}" --yes \
  --to "$erin 4 ada + 2 $policy.$asset_name" --to "$dave 3 ada"
txid="$(expect_sent send-token-host)"
expect_paid send-token-host "$erin" "$txid" 4000000 "$policy" "$asset_name" 2
expect_paid send-token-host "$dave" "$txid" 3000000 "$policy" "$asset_name" 0
say "send: ada and a token to two addresses through the mounted tree, on the chain"

# What the wallet holds, read from the chain: the ada it has in all, and the
# tokens it has in all. A payment that asks for more than these is the
# insufficient one, whatever the fees and the minimums are.
held_lovelace() { chain "$carol" | jq -r '[.[] | (.value | tonumber)] | add // 0'; }
held_tokens() {
  chain "$carol" | jq -r --arg p "$policy" --arg n "$asset_name" \
    '[.[] | .asset_list[]? | select(.policy_id == $p and .asset_name == $n) | (.quantity | tonumber)] | add // 0'
}
snapshot() { chain "$1" | jq -S -c 'sort_by(.tx_hash, .tx_index)'; }

# refused: status 27, nothing on standard output, a reason that names the
# shortfall, and the chain as it was
expect_refused() { # LABEL WORDS-STANDARD-ERROR-MUST-HAVE COMMAND...
  local label="$1" words="$2"
  shift 2
  local carol_before dave_before
  carol_before="$(snapshot "$carol")"
  dave_before="$(snapshot "$dave")"
  run "$label" "$@"
  [ "$status" -eq 27 ] ||
    fail "$label: ended with status $status, expected 27: $(tail -n 3 "$work/evidence/$label.err")"
  [ ! -s "$work/evidence/$label.out" ] || fail "$label: printed on standard output"
  grep -q -- "$words" "$work/evidence/$label.err" ||
    fail "$label: standard error does not say '$words': $(cat "$work/evidence/$label.err")"
  [ "$(snapshot "$carol")" = "$carol_before" ] || fail "$label: the wallet's outputs changed"
  [ "$(snapshot "$dave")" = "$dave_before" ] || fail "$label: the recipient's outputs changed"
}

# more ada than the wallet holds in all, one ada more, through cwt and through the host
beyond_ada="$(($(held_lovelace) / 1000000 + 1))"
expect_refused send-short-ada 'short by' "$cwt" send "${carol_signer[@]}" "${send_args[@]}" --yes \
  --to "$dave $beyond_ada ada"
expect_refused send-short-ada-host 'short by' "$host" wallet send "${carol_signer[@]}" "${send_args[@]}" --yes \
  --to "$dave $beyond_ada ada"
# one token more than the wallet holds, and a token it holds none of
beyond_tokens="$(($(held_tokens) + 1))"
expect_refused send-short-token "short by 1 of $policy.$asset_name" \
  "$cwt" send "${carol_signer[@]}" "${send_args[@]}" --yes \
  --to "$dave 5 ada + $beyond_tokens $policy.$asset_name"
expect_refused send-unknown-token "holds none of ${no_token:0:56}.$asset_name" \
  "$cwt" send "${carol_signer[@]}" "${send_args[@]}" --yes \
  --to "$dave 5 ada + 1 ${no_token:0:56}.$asset_name"
say "send: payments the wallet cannot cover are refused with status 27 and move nothing"

# the external signer: send writes a bundle, sign and submit complete it
run send-bundle "$cwt" send --bundle "$work/send-bundle.json" --from "$carol" \
  "${send_args[@]}" --yes --to "$erin 7 ada"
txid="$(expect_sent send-bundle)"
"$cwt" bundle check "$work/send-bundle.json" >/dev/null ||
  fail "cwt bundle check refused the bundle that send wrote"
# the transactions that made the inputs are carried, so version 2
[ "$(jq -r '.version' "$work/send-bundle.json")" = "2" ] ||
  fail "send --bundle wrote version $(jq -r '.version' "$work/send-bundle.json"), not 2: $(tail -n 3 "$work/evidence/send-bundle.err")"
producers="$(jq '.producers | length' "$work/send-bundle.json")"
[ "$producers" -ge 1 ] || fail "the version 2 bundle that send wrote carries no producer"
[ "$(jq '[.producers[].identity | select(test("^[0-9a-f]{64}$"))] | length' "$work/send-bundle.json")" = "$producers" ] ||
  fail "a producer of the bundle that send wrote has no 64-digit identity"
[ "$(jq -r '.transactions[0].identity' "$work/send-bundle.json")" = "$txid" ] ||
  fail "the bundle does not carry the transaction send printed"
[ "$(lovelace_to "$erin" "$txid")" = "0" ] || fail "send --bundle put something on the chain"
# A rule set package that reads the resolved value of the inputs, its identity
# pinned: the bundle is refused by check (22) and by sign (25), each naming the
# shape, with no witness and the passphrase never read; the same bundle under
# a package it conforms to passes the check and is signed; the conforming
# package under a wrong pinned identity is refused by sign (25), naming both
# identities, with no witness and the passphrase never read.
shape_message() { # PACKAGE-DIRECTORY -> the words of the shape's message before its first placeholder
  sed -n 's/^ *sh:message "\([^"{]*\).*/\1/p' "$1"/rules/*.shacl.ttl | head -n 1
}
# The identity of a package as the specification says to reproduce it, with
# standard tools only: the digest of the listing of its files, each line the
# digest of a file and its path, sorted by the bytes of the path.
package_identity() { # PACKAGE-DIRECTORY -> sha256:HEX
  local digest file
  digest="$(
    cd "$1" &&
      while IFS= read -r -d '' file; do
        printf '%s  %s\n' "$(sha256sum <"$file" | cut -d' ' -f1)" "${file#./}"
      done < <(find . -type f -print0 | LC_ALL=C sort -z) |
        sha256sum | cut -d' ' -f1
  )"
  printf 'sha256:%s\n' "$digest"
}
# Sign with the passphrase on descriptor 3 and say how far it was read: the
# bash that runs cwt shares the open file with it, so its position is the answer.
sign_reading() { # LABEL OUT RULES IDENTITY -> $status and $passphrase_read
  local label="$1" out="$2" rules="$3" identity="$4"
  status=0
  POSFILE="$work/evidence/$label.position" bash -c \
    '"$@" ; code=$? ; awk "/^pos:/ {print \$2}" /proc/$$/fdinfo/3 >"$POSFILE" ; exit "$code"' \
    _ "$cwt" sign "$work/send-bundle.json" "${carol_signer[@]}" --out "$out" --rules "$rules" --rules-identity "$identity" \
    >"$work/evidence/$label.out" 2>"$work/evidence/$label.err" 3<"$work/passphrase" || status=$?
  passphrase_read="$(cat "$work/evidence/$label.position")"
}
violated="$rules_dir/input-ceiling"
conforming="$rules_dir/input-ceiling-conforming"
violated_identity="$(package_identity "$violated")"
conforming_identity="$(package_identity "$conforming")"
[ "$violated_identity" != "$conforming_identity" ] ||
  fail "the two packages have one identity: the pin cannot tell them apart"
shape_says="$(shape_message "$violated")"
[ -n "$shape_says" ] || fail "the violating rule set has no shape message to look for"
status=0
"$cwt" bundle check "$work/send-bundle.json" --rules "$violated" \
  --rules-identity "$violated_identity" \
  >"$work/evidence/rule-check.out" 2>"$work/evidence/rule-check.err" || status=$?
[ "$status" -eq 22 ] ||
  fail "cwt bundle check ended with status $status under the violated rule set, expected 22: $(tail -n 3 "$work/evidence/rule-check.err")"
grep -qF -- "$shape_says" "$work/evidence/rule-check.err" ||
  fail "cwt bundle check does not name the shape '$shape_says': $(cat "$work/evidence/rule-check.err")"
grep -qF -- "$violated_identity" "$work/evidence/rule-check.err" ||
  fail "cwt bundle check does not name the package identity $violated_identity: $(cat "$work/evidence/rule-check.err")"
sign_reading rule-sign "$work/rule-refused-witnesses" "$violated" "$violated_identity"
[ "$status" -eq 25 ] ||
  fail "cwt sign ended with status $status under the violated rule set, expected 25: $(tail -n 3 "$work/evidence/rule-sign.err")"
grep -qF -- "$shape_says" "$work/evidence/rule-sign.err" ||
  fail "cwt sign does not name the shape '$shape_says': $(cat "$work/evidence/rule-sign.err")"
[ ! -e "$work/rule-refused-witnesses" ] || fail "cwt sign left an output behind after the refusal"
[ ! -s "$work/evidence/rule-sign.out" ] || fail "cwt sign printed on standard output after the refusal"
[ "$passphrase_read" = "0" ] || fail "cwt sign read $passphrase_read bytes of the passphrase before refusing"
"$cwt" bundle check "$work/send-bundle.json" --rules "$conforming" \
  --rules-identity "$conforming_identity" >/dev/null \
  2>"$work/evidence/rule-control-check.err" ||
  fail "cwt bundle check refused the bundle under the conforming rule set: $(tail -n 3 "$work/evidence/rule-control-check.err")"
sign_reading rule-control-sign "$work/rule-signed-witnesses" "$conforming" "$conforming_identity"
[ "$status" -eq 0 ] ||
  fail "cwt sign ended with status $status under the conforming rule set: $(tail -n 3 "$work/evidence/rule-control-sign.err")"
[ -n "$(find "$work/rule-signed-witnesses" -type f -name '*.witness' 2>/dev/null)" ] ||
  fail "cwt sign wrote no witness under the conforming rule set"
[ "$passphrase_read" -gt 0 ] || fail "the signer read nothing of the passphrase: the reading is not observed"
# the conforming package under the identity of the other package: refused by
# sign before any key or passphrase is read, naming both identities
sign_reading rule-wrong-identity "$work/rule-wrong-identity-witnesses" "$conforming" "$violated_identity"
[ "$status" -eq 25 ] ||
  fail "cwt sign ended with status $status under a wrong pinned identity, expected 25: $(tail -n 3 "$work/evidence/rule-wrong-identity.err")"
grep -qF -- "$violated_identity" "$work/evidence/rule-wrong-identity.err" ||
  fail "cwt sign does not name the pinned identity $violated_identity: $(cat "$work/evidence/rule-wrong-identity.err")"
grep -qF -- "$conforming_identity" "$work/evidence/rule-wrong-identity.err" ||
  fail "cwt sign does not name the identity found $conforming_identity: $(cat "$work/evidence/rule-wrong-identity.err")"
[ ! -e "$work/rule-wrong-identity-witnesses" ] || fail "cwt sign left an output behind after the identity refusal"
[ ! -s "$work/evidence/rule-wrong-identity.out" ] || fail "cwt sign printed on standard output after the identity refusal"
[ "$passphrase_read" = "0" ] || fail "cwt sign read $passphrase_read bytes of the passphrase before refusing the identity"
say "rules: the version 2 bundle is refused by a rule set package on the resolved value of its inputs, identity pinned (check 22, sign 25, no witness, passphrase unread), passes and is signed under a conforming package, and is refused by sign (25) under a wrong pinned identity, naming both"
"$cwt" sign "$work/send-bundle.json" "${carol_signer[@]}" --out "$work/send-witnesses" \
  3<"$work/passphrase" >/dev/null 2>"$work/evidence/send-sign.err" ||
  fail "cwt sign refused the bundle: $(tail -n 3 "$work/evidence/send-sign.err")"
"$cwt" submit "$work/send-bundle.json" --witnesses "$work/send-witnesses" \
  "${send_args[@]}" >"$work/evidence/send-submit.out" 2>"$work/evidence/send-submit.err" ||
  fail "cwt submit refused the bundle: $(tail -n 3 "$work/evidence/send-submit.err")"
expect_paid send-bundle "$erin" "$txid" 7000000 "$no_token" 00 0
say "send: the version 2 bundle for an external signer, checked, signed and submitted, is on the chain"


# --- reference scripts and datums: what send selects ---------------------------
# An address holds a large output (100 ada) that carries a reference script
# (native or Plutus), or an inline datum, or a datum hash, and a smaller plain
# one (10 ada). Payment 1 (5 ada) is covered by the plain output: it must be paid
# from it only, the recipient must get exactly 5 ada and the wallet must lose
# that and a fee, nothing else. Payment 2 (50 ada) only the large output could
# cover: it must be refused with status 27 and move nothing. Every case is run and
# recorded in evidence/carriers.txt before the leg fails, so that one run measures
# all of them. What send selected is read from the chain: the outputs of the
# address that were there before the payment and are not after. A rejected
# transaction leaves none: its selection is then the change line it printed.
carrier_failures=0
carrier_record() { echo "$*" | tee -a "$work/evidence/carriers.txt" >&2; }
carrier_miss() { # WORDS: one case did not come out as it must
  carrier_failures=$((carrier_failures + 1))
  carrier_record "MISS $*"
}
references() { # ADDRESS -> the sorted references of its outputs, as a JSON array
  chain "$1" | jq -c '[.[] | "\(.tx_hash)#\(.tx_index)"] | sort'
}
total_at() { # ADDRESS -> the lovelace of its outputs, in all
  chain "$1" | jq -r '[.[] | (.value | tonumber)] | add // 0'
}
carries() { # ADDRESS CARRIER -> yes when the large output carries what CARRIER says
  chain "$1" | jq -r --arg c "$2" '.[] | select((.value | tonumber) == 100000000)
    | if $c == "reference-script" or $c == "plutus-reference-script" then (.reference_script != null)
      elif $c == "inline-datum" then (.inline_datum != null)
      elif $c == "datum-hash" then (.datum_hash != null)
      else (.reference_script == null and .inline_datum == null and .datum_hash == null) end
    | if . then "yes" else "no" end'
}

# The fee a transaction on the chain paid, from the provider: what its inputs
# held less what its outputs hold (the transaction mints, withdraws and donates
# nothing); nothing when the provider knows no such transaction.
fee_of() { # TXID
  curl -fsS -X POST -H 'content-type: application/json' \
    -d "$(jq -c -n --arg t "$1" '{_tx_hashes: [$t], _inputs: true}')" \
    "$provider_url/tx_info" | tee "$work/evidence/tx-info-$1.json" | jq -r '.[0] | select(. != null) | ([.inputs[].value | tonumber] | add) - ([.outputs[].value | tonumber] | add)'
}

# The judgements: one problem per line, each starting with the name of the
# check that failed (status, spent, paid, fee, loss, back, recipient,
# stdout, wallet), nothing when the run came out right.
covered_problems() { # STATUS SPENT PAID FEE LOST WANT PAYING
  [ "$1" -eq 0 ] || echo "status: $1, expected 0"
  [ "$2" = "$6" ] || echo "spent: [${2:-none}], expected [$6]"
  [ "$3" = "$7" ] || echo "paid: the recipient got $3 lovelace, expected exactly $7"
  [ "$4" -gt 0 ] 2>/dev/null || echo "fee: the transaction paid $4 lovelace of fee"
  [ "$5" = "$(($7 + $4))" ] 2>/dev/null ||
    echo "loss: the wallet lost $5 lovelace, expected the payment $7 and the fee $4"
}
refused_problems() { # STATUS STDOUT-BYTES WALLET-CHANGED RECIPIENT-CHANGED
  [ "$1" -eq 27 ] || echo "status: $1, expected 27"
  [ "$2" -eq 0 ] || echo "stdout: printed $2 bytes on standard output"
  [ "$3" = "no" ] || echo "wallet: the outputs of the wallet changed"
  [ "$4" = "no" ] || echo "recipient: the outputs of the recipient changed"
}
token_problems() { # TOKENS-BACK-IN-CHANGE TOKENS-TO-RECIPIENT WANTED
  [ "$1" = "$3" ] || echo "back: the change holds $1 of the token, expected $3"
  [ "$2" = "0" ] || echo "recipient: the recipient holds $2 of the token, expected 0"
}

# The judgements can fail: each is handed a run that differs from a right one by
# one fault, and must name that check and no other.
only() { # CHECK PROBLEMS -> true when CHECK is the only check that failed
  [ "$(sed 's/:.*//' <<<"$2")" = "$1" ]
}
[ -z "$(covered_problems 0 small 5000000 165633 5165633 small 5000000)" ] ||
  fail "the covered-payment judgement refuses a right run"
only status "$(covered_problems 15 small 5000000 165633 5165633 small 5000000)" ||
  fail "the covered-payment judgement does not name the status alone"
only spent "$(covered_problems 0 large 5000000 165633 5165633 small 5000000)" ||
  fail "the covered-payment judgement does not name the carrier spent alone"
only paid "$(covered_problems 0 small 4000000 165633 5165633 small 5000000)" ||
  fail "the covered-payment judgement does not name an underpaid recipient alone"
only fee "$(covered_problems 0 small 5000000 0 5000000 small 5000000)" ||
  fail "the covered-payment judgement does not name a missing fee alone"
only loss "$(covered_problems 0 small 5000000 165633 5665633 small 5000000)" ||
  fail "the covered-payment judgement does not name a change short of the rest alone"
[ -z "$(refused_problems 27 0 no no)" ] ||
  fail "the refusal judgement refuses a right run"
only status "$(refused_problems 1 0 no no)" ||
  fail "the refusal judgement does not name the status alone"
only stdout "$(refused_problems 27 65 no no)" ||
  fail "the refusal judgement does not name a print on standard output alone"
only wallet "$(refused_problems 27 0 yes no)" ||
  fail "the refusal judgement does not name a changed wallet alone"
only recipient "$(refused_problems 27 0 no yes)" ||
  fail "the refusal judgement does not name a changed recipient alone"
[ -z "$(token_problems 1000 0 1000)" ] ||
  fail "the token judgement refuses a right run"
only back "$(token_problems 0 0 1000)" ||
  fail "the token judgement does not name a change that lost the tokens alone"
only recipient "$(token_problems 1000 400 1000)" ||
  fail "the token judgement does not name tokens sent to the recipient alone"
# and the reading of a fee can fail: a transaction nobody made has none
[ -z "$(fee_of "$nothing")" ] || fail "the provider shows a fee for a transaction nobody made"

# a Plutus script of the blueprint, as the reference script of one carrier
plutus_hex="$(jq -r '.validators[0].compiledCode' "$blueprint")"
plutus_language="$(jq -r '.preamble.plutusVersion' "$blueprint")"
[[ "$plutus_hex" =~ ^[0-9a-f]+$ ]] || fail "the blueprint holds no compiled validator"
[[ "$plutus_language" =~ ^v[123]$ ]] || fail "the blueprint names no Plutus language: $plutus_language"

# the seeding spends a plain output of the funder: one holding a token would burn it
seeded_address=""
seed_outputs() { # NAME CARRIER -> the new wallet's address in $seeded_address
  local name="$1" carrier="$2" input lovelace
  local plutus_args=()
  [ "$carrier" != "plutus-reference-script" ] ||
    plutus_args=(--plutus-script "$plutus_hex" --plutus-language "$plutus_language")
  seeded_address="$(make_wallet "$name")"
  input="$(chain "$carol" | jq -r '[.[] | select((.asset_list | length) == 0)] | sort_by(.value | tonumber) | reverse | .[0] | "\(.tx_hash)#\(.tx_index)"')"
  lovelace="$(chain "$carol" | jq -r '[.[] | select((.asset_list | length) == 0)] | sort_by(.value | tonumber) | reverse | .[0].value | tonumber')"
  "$seed" --funder "$carol" --address "$seeded_address" --tx-in "$input" \
    --lovelace "$lovelace" --carrier "$carrier" "${plutus_args[@]}" \
    --network-magic "$magic" --out "$work/seed-$name.json" ||
    fail "the seeding setup failed for $name"
  "$cwt" sign "$work/seed-$name.json" "${carol_signer[@]}" \
    3<"$work/passphrase" >/dev/null 2>"$work/evidence/seed-$name-sign.err" ||
    fail "cwt sign refused the seeding bundle of $name: $(tail -n 3 "$work/evidence/seed-$name-sign.err")"
  "$cwt" submit "$work/seed-$name.json" "${send_args[@]}" \
    >"$work/evidence/seed-$name.out" 2>"$work/evidence/seed-$name.err" ||
    fail "cwt submit refused the seeding bundle of $name: $(tail -n 3 "$work/evidence/seed-$name.err")"
  chain "$seeded_address" >"$work/evidence/outputs-$name.json"
  [ "$(chain "$seeded_address" | jq length)" = "2" ] ||
    fail "$name: the address does not hold the two seeded outputs: $(cat "$work/evidence/outputs-$name.json")"
  [ "$(carries "$seeded_address" "$carrier")" = "yes" ] ||
    fail "$name: the provider does not show the large output carrying $carrier: $(cat "$work/evidence/outputs-$name.json")"
}

# what a payment of ADA ada from NAME's wallet did: sets $status, $spent (the
# references gone from the address), $paid (lovelace the recipient got from the
# transaction), $fee_paid (the fee the chain says the transaction paid), $lost (lovelace
# the wallet lost in all); the run is in evidence/NAME.*
pay_from() { # NAME ADDRESS ADA
  local name="$1" address="$2" ada="$3" before_total after_total txid
  local signer=(--signing-key-vault "$work/$name.vault" --passphrase-fd 3)
  local before after
  before="$(references "$address")"
  before_total="$(total_at "$address")"
  run "$name" "$cwt" send "${signer[@]}" "${send_args[@]}" --yes --to "$dave $ada ada"
  after="$(references "$address")"
  after_total="$(total_at "$address")"
  spent="$(jq -c -n --argjson b "$before" --argjson a "$after" '[$b[] | select(. as $r | $a | index($r) | not)]')"
  txid="$(cat "$work/evidence/$name.out")"
  paid=0
  [[ "$txid" =~ ^[0-9a-f]{64}$ ]] && paid="$(lovelace_to "$dave" "$txid")"
  lost=$((before_total - after_total))
  fee_paid=0
  [[ "$txid" =~ ^[0-9a-f]{64}$ ]] && fee_paid="$(fee_of "$txid")"
  [ -n "$fee_paid" ] || fee_paid=0
  sent_id="$txid"
}
kinds_of() { # NAME SPENT-JSON -> large, small or large+small, from the outputs read before
  jq -r -n --argjson s "$2" --slurpfile o "$work/evidence/outputs-$1.json" \
    '[$s[] as $r | $o[0][] | select("\(.tx_hash)#\(.tx_index)" == $r) | if (.value | tonumber) == 100000000 then "large" else "small" end] | sort | join("+")'
}

carrier_case() { # CARRIER PAYMENT-ADA WANT-SPENT(small|large|refused)
  local carrier="$1" ada="$2" want="$3" name kinds problems
  name="carrier-$carrier-$ada"
  seed_outputs "$name" "$carrier"
  local address="$seeded_address" wallet_before dave_before
  wallet_before="$(snapshot "$address")"
  dave_before="$(snapshot "$dave")"
  pay_from "$name" "$address" "$ada"
  kinds="$(kinds_of "$name" "$spent")"
  carrier_record "CASE carrier=$carrier payment=${ada}ada status=$status spent=[${kinds:-none}] paid=$paid fee=$fee_paid lost=$lost stdout=$(wc -c <"$work/evidence/$name.out")bytes stderr=\"$(tail -n 2 "$work/evidence/$name.err" | tr '\n' '|')\""
  if [ "$want" = refused ]; then
    local wallet_changed=no dave_changed=no
    [ "$(snapshot "$address")" = "$wallet_before" ] || wallet_changed=yes
    [ "$(snapshot "$dave")" = "$dave_before" ] || dave_changed=yes
    problems="$(refused_problems "$status" "$(wc -c <"$work/evidence/$name.out")" "$wallet_changed" "$dave_changed")"
  else
    problems="$(covered_problems "$status" "$kinds" "$paid" "$fee_paid" "$lost" "$want" $((ada * 1000000)))"
  fi
  [ -z "$problems" ] || carrier_miss "$name: $(tr '\n' ';' <<<"$problems")"
}

# tokens stay selectable, as they are: the wallet's only output that covers the
# payment holds a token; it is spent and the change returns the token
token_case() {
  local name="carrier-tokens-50" asset_name="6d696e74" large token_ref policy mint_id kinds problems
  seed_outputs "$name" none
  local address="$seeded_address"
  large="$(chain "$address" | jq -r '.[] | select((.value | tonumber) == 100000000) | "\(.tx_hash)#\(.tx_index)"')"
  policy="$("$mint" --address "$address" --tx-in "$large" --lovelace 100000000 \
    --asset-name "$asset_name" --quantity 1000 --network-magic "$magic" \
    --out "$work/mint-$name.json")"
  "$cwt" sign "$work/mint-$name.json" --signing-key-vault "$work/$name.vault" --passphrase-fd 3 \
    3<"$work/passphrase" >/dev/null 2>"$work/evidence/mint-$name-sign.err" ||
    fail "cwt sign refused the mint bundle of $name: $(tail -n 3 "$work/evidence/mint-$name-sign.err")"
  "$cwt" submit "$work/mint-$name.json" "${send_args[@]}" \
    >"$work/evidence/mint-$name.out" 2>"$work/evidence/mint-$name.err" ||
    fail "cwt submit refused the mint bundle of $name: $(tail -n 3 "$work/evidence/mint-$name.err")"
  mint_id="$(jq -r '.transactions[0].identity' "$work/mint-$name.json")"
  token_ref="$mint_id#0"
  [ "$(tokens_to "$address" "$mint_id" "$policy" "$asset_name")" = "1000" ] ||
    fail "$name: the wallet does not hold the token it minted"
  pay_from "$name" "$address" 50
  kinds=other
  [ "$spent" = "[\"$token_ref\"]" ] && kinds=token
  local back=0 to_recipient=0
  if [[ "$sent_id" =~ ^[0-9a-f]{64}$ ]]; then
    back="$(tokens_to "$address" "$sent_id" "$policy" "$asset_name")"
    to_recipient="$(tokens_to "$dave" "$sent_id" "$policy" "$asset_name")"
  fi
  carrier_record "CASE carrier=tokens payment=50ada status=$status spent=[$kinds] paid=$paid fee=$fee_paid lost=$lost token-in-change=$back token-to-recipient=$to_recipient"
  problems="$(covered_problems "$status" "$kinds" "$paid" "$fee_paid" "$lost" token 50000000)
$(token_problems "$back" "$to_recipient" 1000)"
  problems="$(grep -v '^$' <<<"$problems" || true)"
  [ -z "$problems" ] || carrier_miss "$name: $(tr '\n' ';' <<<"$problems")"
}

: >"$work/evidence/carriers.txt"
carrier_case none 5 large
token_case
for carrier in reference-script plutus-reference-script inline-datum datum-hash; do
  carrier_case "$carrier" 5 small
  carrier_case "$carrier" 50 refused
done
[ "$carrier_failures" -eq 0 ] ||
  fail "send selected an output carrying a reference script or a datum, or paid wrongly, in $carrier_failures check(s); see evidence/carriers.txt"
say "carriers: a payment the plain output covers is paid from it only and exactly, and one only the large output could cover is refused with status 27 and moves nothing, for a native and a Plutus reference script, an inline datum and a datum hash; an output holding a token is spent and the change returns the token"

say "OK: $count transactions landed, resumed after the first, and skipped on the rerun; send paid ada and a token, refused what it could not cover, and wrote a bundle for an external signer that a rule on the value of its inputs refuses"
