#!/usr/bin/env bash
# End-to-end tests against a real Nix installation.
#
# usage: test/integration.sh SHENIX_BINARY [LINKFARM]
#   LINKFARM: optional store path of a linkFarm of tools (bin/bash, bin/tr, ...)
#             to exercise SHENIX_PATH mode.
# The commands used must resolve into /nix/store via PATH (e.g. `nix develop`).
set -euo pipefail

shenix=$(realpath "$1")
farm=${2:-}
root=${SHENIX_TEST_DIR:-$PWD/.shenix-test}
failures=0

pass() { echo "ok   - $1"; }
fail() { echo "FAIL - $1"; failures=$((failures + 1)); }
check() { local name=$1; shift; if "$@"; then pass "$name"; else fail "$name"; fi; }
fresh() { rm -rf "$root/$1"; mkdir -p "$root/$1"; cd "$root/$1"; }
in_store() { [[ $(readlink "$1") == "$2"/nix/store/* ]]; }

for tool in bash cp mkdir chmod tr wc touch cat; do
  [[ $(realpath "$(command -v "$tool")") == /nix/store/* ]] ||
    { echo "$tool is not from /nix/store; run inside 'nix develop'"; exit 2; }
done
chmod -R u+w "$root" 2>/dev/null || true
rm -rf "$root"

fresh stdout-link
"$shenix" -c 'echo hello | tr a-z A-Z > shout'
check "'>' links stdout into the store" in_store shout ""
check "'>' content" test "$(cat shout)" = HELLO

fresh caching
nonce="cache-me-$(date +%s%N)" # fresh derivations on every run of this script
"$shenix" -c "echo $nonce | tr a-z A-Z" >/dev/null
log=$("$shenix" -v -c "echo $nonce | wc -c" 2>&1 >/dev/null)
check "shared prefix step is cached" grep -q "\[1/2\] echo $nonce  cached" <<<"$log"
check "new step is built" grep -q '\[2/2\] wc -c  building' <<<"$log"
log=$("$shenix" -v -c "echo $nonce | wc -c" 2>&1 >/dev/null)
check "identical rerun is fully cached" grep -q '\[2/2\] wc -c  cached' <<<"$log"

fresh failure
rc=0; "$shenix" -c 'ls /does-not-exist > nope' 2>/dev/null || rc=$?
check "failing step exits 1" test "$rc" = 1
check "failing step links nothing" test ! -e nope -a ! -L nope

fresh stdin
printf 'b\na\n' > in.txt
check "'<' feeds the first step" test "$("$shenix" -c 'tr a-z A-Z < in.txt')" = "$(printf 'B\nA')"
"$shenix" -c 'tr a-z A-Z < in.txt > upper'
check "'<' accepts an earlier result" test "$("$shenix" -c 'cat < upper')" = "$(printf 'B\nA')"

fresh outputs
"$shenix" -c 'touch ./out/made'
check "detected output is linked" in_store out/made ""
printf 'x\n' > in.txt
"$shenix" -c 'cp ./in.txt ./copy.txt'
check "existing input is staged" test "$(cat copy.txt)" = "$(cat in.txt)"
"$shenix" -c 'touch ./later | cat ./later > seen'
check "later step sees earlier output" test -L later -a -L seen

fresh custom-store
store="$root/store"
SHENIX_STORE="local?root=$store" "$shenix" -c 'echo isolated > iso'
check "SHENIX_STORE builds into that store" in_store iso "$store"
check "SHENIX_STORE content" test "$(cat iso)" = isolated

if [[ -n $farm ]]; then
  fresh linkfarm
  out=$(env -i SHENIX_PATH="$farm" SHENIX_NIX="${SHENIX_NIX:-$(command -v nix)}" "$shenix" -c 'echo b a | tr a-z A-Z')
  check "SHENIX_PATH resolves from the linkFarm" test "$out" = "B A"
  rc=0; env -i SHENIX_PATH="$farm" SHENIX_NIX="${SHENIX_NIX:-$(command -v nix)}" "$shenix" -c 'no-such-tool' 2>/dev/null || rc=$?
  check "SHENIX_PATH reports missing commands" test "$rc" = 1
fi

chmod -R u+w "$root" 2>/dev/null || true
echo "$failures failure(s)"
[[ $failures == 0 ]]
