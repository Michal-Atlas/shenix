# shenix

A shell where **every step of a pipeline is a Nix derivation**.

```console
$ cat build.shx
echo hello > greeting
cat <*greeting | tr a-z A-Z > shout
echo start > log
for i in 1 2 3; do
  sh -c "echo $i >> log" <*>log
done
$ shenix --verbose=steps build.shx
[cached] echo hello
[todo] cat <*greeting
[todo] tr a-z A-Z
[cached] echo start
[cached] sh -c 'echo 1 >> log' <*>log
[cached] sh -c 'echo 2 >> log' <*>log
[cached] sh -c 'echo 3 >> log' <*>log
$ cat shout log
HELLO
start
1
2
3
```

## Files are explicit

Arguments are passed to the command verbatim unless they carry a marker. The
marker is removed from the command that actually runs.

| Marker   | Meaning | In the sandbox |
|----------|---------|----------------|
| `<*path` | input   | the last version written by an earlier command, otherwise the file from the real world; staged at `path` (an absolute `path` is replaced by its store path) |
| `>*path` | output  | the command must create `path` (relative); it is linked back into the working directory |
| `<*>path`| modified | staged like `<*`, collected like `>*` |

`< file` reads like `<*file`; `> file` writes the step's stdout to `file`;
`>> file` appends it to `file`'s current content (from its last writer, or
the disk), creating the file if needed. In a loop,
`for i in {1..3}; do echo $i >> log; done` makes each iteration depend on the
previous one.
`grep nix <*/etc/passwd` reads the host's file; plain `grep nix /etc/passwd`
reads the sandbox's.

## Scripts: one derivation, tracked dependencies

A script (`shenix FILE`, `shenix -c '…; …'`, or piped on stdin) is interpreted
line by line without building anything:

* every step of every line becomes a derivation (`nix derivation add`);
* shenix tracks who last wrote each file. A step depends on another **only** if
  it reads a file that step wrote, or reads its stdout through `|`. Unrelated
  lines are independent and cache separately;
* at the end, one root derivation is realised by a single `nix build`. Like a
  classic shell script's output, the root's output **is** the concatenation of
  every unredirected stdout, in order, so every step runs, even one whose
  stdout turns out empty (e.g. `sleep`). The root also depends on every other
  step, so all written files get built. shenix prints the root's output and
  links every written file into the working directory.

If any step fails, the whole script fails: nothing is printed or linked and the
exit code is 1. `exit N` stops interpreting; what came before is built and the
script exits with `N`.

Brace expansion works as in bash and happens before variables are expanded:
`{a,b}`, nested `{a,b{1,2}}`, sequences `{1..10}`, `{10..1}`, `{1..10..3}`,
`{a..e}`, zero-padded `{01..10}`, with prefixes and suffixes (`f{1,2}.txt`).
Quoted braces and non-brace text like `{a}` or `{}` stay literal. A marked
word expands to several marked files (`<*f{1,2}` is `<*f1 <*f2`); a redirection
target must stay a single word.

Parse errors point at the problem:

```console
$ shenix -c 'echo hi > > out'
shenix: parse error at 1:11: '>' must be followed by a file name, found '>' (write '>>' without a space to append)
  1 | echo hi > > out
    |           ^
```

Unsupported shell syntax (`&&`, `||`, `&`, `( )`, backticks, `2>`) is
reported as such rather than misread.

Command groups collect the stdout of several lines, as in bash:

```sh
{ echo header; sort <*data } > report     # the trailing ';' before '}' is optional
{ echo b; echo a } | sort                 # a group can feed a pipeline
for i in {1..3}; do { echo $i; date } >> log; done
```

The group's output is one more derivation (the concatenation of its lines'
unredirected stdout), redirected or piped like any step's stdout. Files
written inside a group are tracked and linked as usual. A standalone `}`
closes the group even in the middle of a command, so write `echo '}'` there.

`for NAME in WORDS; do …; done` unrolls into one copy of the body per word,
with `$NAME` / `${NAME}` expanded (not inside single quotes). Iterations see
each other through files: with `<*>log`, each iteration depends on the previous
one's version of `log`. Statements are separated by `;` or newlines; `#` starts
a comment.

The interactive shell builds each entry immediately but keeps the tracked
writers, so later entries depend on the derivations of earlier ones. An
unfinished `for` continues on the next line.

## Pipelines

* `a | b | c` registers one derivation per command; each step reads the
  previous step's `$out/stdout` as stdin.
* A non-zero exit of any step fails its build.
* Builtins: `cd`, `exit`.
* Links point into the store but are not GC roots; `nix store gc` may remove
  their targets.

No Nix expressions are evaluated: derivations are written as JSON directly, so
no `--impure` is needed. Every nix call passes `--option substitute false`.

## Dry run

`--dry-run` (`-n`) interprets the script and registers its derivations, but
builds, runs and links nothing. It prints the dependency tree instead: the
steps nothing depends on at the top, each followed by what it reads (from disk
or from which command), where its stdout goes, which files it writes, and the
steps it depends on. A dependency shared by several steps is expanded once.

```console
$ shenix --dry-run -c 'echo hi > a; cat <*a | tr a-z A-Z; sort <*in >*out'
dry run: 4 steps, 1 cached, 3 to build; nothing was run
script (prints the stdout of 2 steps)
├── [todo] tr a-z A-Z
│   │ ← stdin from: cat <*a
│   │ → stdout: printed
│   └── [todo] cat <*a
│       │ ← reads a from: echo hi
│       │ → stdout: piped into the next command
│       └── [cached] echo hi
│             → stdout: > a
└── [todo] sort <*in >*out
      ← reads in from disk
      → stdout: printed
      → writes out
would link: a, out
```

Add `--verbose=paths` to see each step's `.drv` and output path.

## Verbosity

`-v` shows build progress through [nix-output-monitor](https://github.com/maralorn/nix-output-monitor).
Repeating it adds more; `--verbose=FLAGS` picks exactly what you want, and both combine.

| Flag       | Shows | Enabled by |
|------------|-------|------------|
| `progress` | nom's live build progress | `-v` |
| `steps`    | `[cached]` / `[todo]` per step before building | `-vv` |
| `inputs`   | files imported into the store | `-vv` |
| `links`    | links created in the working directory | `-vv` |
| `resolve`  | which binary each command resolved to | `-vvv` |
| `paths`    | full store paths in all of the above (shortened otherwise) | `-vvv` |
| `logs`     | full build logs | `-vvvv` |
| `nix`      | every `nix` command shenix runs | `-vvvv` |

Example: `shenix --verbose=steps,paths -c 'echo hi | wc -c'`.

## Environment

| Variable        | Meaning |
|-----------------|---------|
| `SHENIX_PATH`   | Store path (or link to one) of a `linkFarm` of binaries; used as the sandbox `PATH`. Without it, each command is looked up on your `PATH`, and the store path it lives in is added to the step. |
| `SHENIX_STORE`  | A store to use instead of the default one (`--store`), e.g. `local?root=/tmp/st` or a path. Needed tools are copied there first. |
| `SHENIX_SYSTEM` | Derivation `system` (default: the host). |
| `SHENIX_NIX`    | The `nix` binary (the flake package defaults it to its pinned Nix). |
| `SHENIX_NOM`    | The `nom` binary used for `progress` (the flake package defaults it to its pinned nom). |

## Development

```console
nix build             # build (runs the unit tests)
nix flake check       # build + hlint + fourmolu
nix develop -c test/integration.sh ./result/bin/shenix
```
