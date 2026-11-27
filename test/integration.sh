#!/usr/bin/env bash
# End-to-end tests against a real Nix installation.
#
# usage: test/integration.sh SHENIX_BINARY [LINKFARM]
#   LINKFARM: optional store path of a linkFarm of tools (bin/bash, bin/tr, ...)
#             to exercise SHENIX_PATH mode.
# The commands used must resolve into /nix/store via PATH (e.g. `nix develop`).
set -euo pipefail

shenix_bin=$(realpath "$1")
timeout_bin=$(command -v timeout)
# Never let a hung build stall the whole suite.
run_shenix() { "$timeout_bin" 300 "$shenix_bin" "$@"; }
farm=${2:-}
root=${SHENIX_TEST_DIR:-$PWD/.shenix-test}
failures=0

pass() { echo "ok   - $1"; }
fail() { echo "FAIL - $1"; failures=$((failures + 1)); }
check() { local name=$1; shift; if "$@"; then pass "$name"; else fail "$name"; fi; }
fresh() { rm -rf "$root/$1"; mkdir -p "$root/$1"; cd "$root/$1"; }
in_store() { [[ $(readlink "$1") == "$2"/nix/store/* ]]; }

for tool in bash cp mkdir chmod tr wc touch cat grep; do
  [[ $(realpath "$(command -v "$tool")") == /nix/store/* ]] ||
    { echo "$tool is not from /nix/store; run inside 'nix develop'"; exit 2; }
done
chmod -R u+w "$root" 2>/dev/null || true
rm -rf "$root"

fresh stdout-link
run_shenix -c 'echo hello | tr a-z A-Z > shout'
check "'>' links stdout into the store" in_store shout ""
check "'>' content" test "$(cat shout)" = HELLO

fresh caching
nonce="cache-me-$(date +%s%N)" # fresh derivations on every run of this script
run_shenix -c "echo $nonce | tr a-z A-Z" >/dev/null
log=$(run_shenix --verbose=steps -c "echo $nonce | wc -c" 2>&1 >/dev/null)
check "shared prefix step is cached" grep -qx "\[cached\] echo $nonce" <<<"$log"
check "new step is still to build" grep -qx '\[todo\] wc -c' <<<"$log"
check "paths are hidden by default" bash -c '! grep -q /nix/store <<<"$1"' _ "$log"
log=$(run_shenix --verbose=steps,paths -c "echo $nonce | wc -c" 2>&1 >/dev/null)
check "identical rerun is fully cached" grep -q '^\[cached\] wc -c  /nix/store/' <<<"$log"
out=$(run_shenix -v -c "echo $nonce-nom | tr a-z A-Z" 2>/dev/null)
check "-v builds through nom" test "$out" = "${nonce^^}-NOM"

fresh failure
rc=0; run_shenix -c 'ls /does-not-exist > nope' 2>/dev/null || rc=$?
check "failing step exits 1" test "$rc" = 1
rc=0; run_shenix -v -c 'ls /does-not-exist' >/dev/null 2>&1 || rc=$?
check "failing step under nom exits 1" test "$rc" = 1
check "failing step links nothing" test ! -e nope -a ! -L nope

fresh stdin
printf 'b\na\n' > in.txt
log=$(run_shenix --verbose=inputs -c 'cat < in.txt' 2>&1 >/dev/null)
check "--verbose=inputs reports the import" grep -q '^input in.txt ' <<<"$log"
check "'<' feeds the first step" test "$(run_shenix -c 'tr a-z A-Z < in.txt')" = "$(printf 'B\nA')"
run_shenix -c 'tr a-z A-Z < in.txt > upper'
check "'<' accepts an earlier result" test "$(run_shenix -c 'cat < upper')" = "$(printf 'B\nA')"

fresh outputs
run_shenix -c 'touch ./out/made'
check "detected output is linked" in_store out/made ""
printf 'x\n' > in.txt
run_shenix -c 'cp ./in.txt ./copy.txt'
check "existing input is staged" test "$(cat copy.txt)" = "$(cat in.txt)"
run_shenix -c 'touch ./later | cat ./later > seen'
check "later step sees earlier output" test -L later -a -L seen

fresh host-files
expected=$(grep 'nix' /etc/passwd || true)
if [[ -n $expected ]]; then
  check "grep 'nix' /etc/passwd reads the host's file" \
    test "$(run_shenix -c "grep 'nix' /etc/passwd")" = "$expected"
else
  echo "skip - /etc/passwd has no 'nix' line on this host"
fi
printf 'alpha\nnix-beta\n' > "$root/host.txt"
check "absolute host file outside cwd is imported" \
  test "$(run_shenix -c "grep nix $root/host.txt")" = "nix-beta"
check "devices are left to the sandbox" test "$(run_shenix -c 'cat /dev/null')" = ""

fresh custom-store
store="$root/store"
SHENIX_STORE="local?root=$store" run_shenix -c 'echo isolated > iso'
check "SHENIX_STORE builds into that store" in_store iso "$store"
check "SHENIX_STORE content" test "$(cat iso)" = isolated

if [[ -n $farm ]]; then
  fresh linkfarm
  out=$(env -i SHENIX_PATH="$farm" SHENIX_NIX="${SHENIX_NIX:-$(command -v nix)}" "$timeout_bin" 300 "$shenix_bin" -c 'echo b a | tr a-z A-Z')
  check "SHENIX_PATH resolves from the linkFarm" test "$out" = "B A"
  rc=0; env -i SHENIX_PATH="$farm" SHENIX_NIX="${SHENIX_NIX:-$(command -v nix)}" "$timeout_bin" 300 "$shenix_bin" -c 'no-such-tool' 2>/dev/null || rc=$?
  check "SHENIX_PATH reports missing commands" test "$rc" = 1
fi

chmod -R u+w "$root" 2>/dev/null || true
echo "$failures failure(s)"
[[ $failures == 0 ]]
