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

for tool in bash cp mkdir chmod tr wc touch cat grep sed sh ls sleep; do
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

fresh markers
run_shenix -c 'touch >*out/made'
check ">* output is linked" in_store out/made ""
printf 'x\n' > in.txt
run_shenix -c 'cp <*in.txt >*copy.txt'
check "<* input is staged" test "$(cat copy.txt)" = "$(cat in.txt)"
check "a file that was only read stays a regular file" test -f in.txt -a ! -L in.txt
run_shenix -c 'touch >*later | cat <*later > seen'
check "later step sees earlier output" test -L later -a -L seen
echo base > f
run_shenix -c "sed -i s/base/edited/ <*>f"
check "<*> edits in place" test "$(cat f)" = edited
rc=0; run_shenix -c 'true >*never' 2>/dev/null || rc=$?
check "an output that is not created fails" test "$rc" = 1
check "unmarked arguments are passed verbatim" test "$(run_shenix -c 'echo ./x /y')" = "./x /y"

fresh host-files
expected=$(grep 'nix' /etc/passwd || true)
if [[ -n $expected ]]; then
  check "grep 'nix' <*/etc/passwd reads the host's file" \
    test "$(run_shenix -c "grep 'nix' <*/etc/passwd")" = "$expected"
else
  echo "skip - /etc/passwd has no 'nix' line on this host"
fi
printf 'alpha\nnix-beta\n' > "$root/host.txt"
check "absolute <* file outside cwd is imported" \
  test "$(run_shenix -c "grep nix <*$root/host.txt")" = "nix-beta"
rc=0; run_shenix -c 'cat <*missing' 2>/dev/null || rc=$?
check "a missing input is an error" test "$rc" = 1

fresh scripts
printf 'echo hi > a\ncat <*a | tr a-z A-Z\n' > two.shx
log=$(run_shenix --verbose=nix two.shx 2>&1 >out.txt)
check "a later line reads an earlier line's file" test "$(cat out.txt)" = HI
check "a script runs exactly one nix build" test "$(grep -c '^\$ .* build ' <<<"$log")" = 1
check "stdin scripts work too" test "$(printf 'echo hi > b\ntr a-z A-Z < b\n' | run_shenix)" = HI
drvs() { grep -o '^\$ [^ ]* derivation show [^ ]*' <<<"$1" | awk '{print $NF}'; }
deps() { "${SHENIX_NIX:-nix}" --extra-experimental-features nix-command derivation show "$1" | grep -o '"drvs":{[^}]*}'; }
log=$(run_shenix --verbose=nix -c "echo x-$$ > p; echo y-$$ > q" 2>&1)
check "independent lines do not depend on each other" test "$(deps "$(drvs "$log" | tail -1)")" = '"drvs":{}'
log=$(run_shenix --verbose=nix -c "echo x-$$ > p; cat <*p" 2>&1 >/dev/null)
check "reading a written file adds a dependency" bash -c '[[ $1 != "\"drvs\":{}" ]]' _ "$(deps "$(drvs "$log" | tail -1)")"
echo start > log
run_shenix -c 'for i in 1 2 3; do sh -c "echo $i >> log" <*>log; done'
check "for iterations see the previous iteration's writes" test "$(cat log)" = "$(printf 'start\n1\n2\n3')"
check "loop variables are not expanded in single quotes" \
  test "$(run_shenix -c "for i in 1; do echo '\$i'; done")" = '$i'
rc=0; run_shenix -c 'echo first > one; ls /does-not-exist' 2>/dev/null || rc=$?
check "a failing line fails the whole script" test "$rc" = 1
check "a failed script links nothing" test ! -e one -a ! -L one
rc=0; out=$(run_shenix -c 'echo before; exit 3; echo after' 2>/dev/null) || rc=$?
check "exit stops the script with its code" test "$rc:$out" = "3:before"
run_shenix -c 'echo "run" >> created.txt; echo "run" >> created.txt'
check "'>>' creates a missing file and appends" test "$(cat created.txt)" = "$(printf 'run\nrun')"
echo old > existing.txt
run_shenix -c 'echo new >> existing.txt'
check "'>>' appends to a file on disk" test "$(cat existing.txt)" = "$(printf 'old\nnew')"
run_shenix -c 'for i in {1..3}; do echo "line $i" >> loop.txt; done'
check "'>>' in a loop chains iterations" test "$(cat loop.txt)" = "$(printf 'line 1\nline 2\nline 3')"
check "brace expansion" test "$(run_shenix -c 'echo {1,2,3} {1..10..3} f{a,b}.txt')" = "1 2 3 1 4 7 10 fa.txt fb.txt"
rc=0; err=$(run_shenix -c $'echo ok\necho hi > > out' 2>&1 >/dev/null) || rc=$?
check "parse errors exit 1" test "$rc" = 1
check "parse errors show line, column and a caret" \
  test "$(head -1 <<<"$err")" = "shenix: parse error at 2:11: '>' must be followed by a file name, found '>' (write '>>' without a space to append)"
check "parse errors quote the source line" grep -qF '  2 | echo hi > > out' <<<"$err"
check "a parse error builds nothing" test ! -e out -a ! -L out
run_shenix -c '{ echo a; echo b } > grp'
check "{ ... } > file collects the group's stdout" test "$(cat grp)" = "$(printf 'a\nb')"
run_shenix -c '{ echo c; echo d; } >> grp'
check "{ ...; } >> file appends" test "$(cat grp)" = "$(printf 'a\nb\nc\nd')"
check "{ ... } | cmd pipes the group" test "$(run_shenix -c '{ echo b; echo a } | sort')" = "$(printf 'a\nb')"
check "an unredirected group prints in place" test "$(run_shenix -c 'echo 1; { echo 2; echo 3 }; echo 4')" = "$(printf '1\n2\n3\n4')"
run_shenix -c '{ echo x > inner; echo y } > outer'
check "files written inside a group are linked" test "$(cat inner):$(cat outer)" = "x:y"
run_shenix -c 'for i in {1..3}; do { echo $i; echo - } >> glog; done'
check "groups in a loop chain through >>" test "$(cat glog)" = "$(printf '1\n-\n2\n-\n3\n-')"
rc=0; run_shenix -c '{ echo a; exit 3; echo b } > gexit' 2>/dev/null || rc=$?
check "exit inside a group completes its redirect" test "$rc:$(cat gexit)" = "3:a"
out=$(run_shenix --dry-run -c 'echo hi > dry-a; cat <*dry-a | tr a-z A-Z; touch >*dry-made')
check "--dry-run builds and links nothing" test ! -e dry-a -a ! -L dry-a -a ! -e dry-made
check "--dry-run shows the dependency tree" grep -qF '└── [' <<<"$out"
check "--dry-run explains where inputs come from" grep -qF '← reads dry-a from: echo hi' <<<"$out"
check "--dry-run lists outputs and links" grep -qF 'would link: dry-a, dry-made' <<<"$out"
out=$(LC_ALL=C LANG=C run_shenix --dry-run -c 'echo hi | wc -c' 2>&1)
check "--dry-run draws its tree under the C locale" grep -qF '└── [' <<<"$out"
printf 'echo héllo\n' > utf8.shx
check "UTF-8 scripts run under the C locale" test "$(LC_ALL=C LANG=C run_shenix utf8.shx)" = "héllo"
check "UTF-8 -c text and file names work under the C locale" \
  test "$(LC_ALL=C LANG=C run_shenix -c 'echo héllo > ü.txt; cat <*ü.txt'):$(cat ü.txt)" = "héllo:héllo"
check "a 101-iteration loop prints every iteration" \
  test "$(run_shenix -c 'for i in {0..100}; do echo 200; done' | grep -c '^200$')" = 101
run_shenix -c 'for i in {1..20}; do echo $i >> ordered; done'
check "a '>>' chain keeps its order under concurrent registration" test "$(cat ordered)" = "$(seq 1 20)"
rc=0; run_shenix -c 'for i in {1..8}; do echo $i > many$i; done; false > bad' 2>/dev/null || rc=$?
check "one failing step among many independent ones fails the script" test "$rc" = 1
check "and nothing is linked" test ! -e many1 -a ! -L many1 -a ! -L bad
printf 'echo one\necho two > f2\necho three | tr a-z A-Z\ncat <*f2\n' > concat.shx
check "script stdout concatenates every unredirected stdout" \
  test "$(run_shenix concat.shx)" = "$(printf 'one\nTHREE\ntwo')"
printf "sleep 1\necho 'flake' > file.txt\nsleep 1\nexit 1\ncat < file.txt\n" > exit.shx
rc=0; out=$(run_shenix exit.shx 2>/dev/null) || rc=$?
check "exit 1 after writes: no output, file written, code 1" test "$rc:$out:$(cat file.txt)" = "1::flake"
log=$(run_shenix --verbose=steps two.shx 2>&1 >/dev/null)
check "rerunning a script is fully cached" bash -c '! grep -q "^\[todo\]" <<<"$1"' _ "$log"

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
