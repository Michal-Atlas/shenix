# shenix

A shell where **every step of a pipeline is a Nix derivation**.

```console
$ shenix -c 'echo hello | tr a-z A-Z > shout'
$ cat shout
HELLO
$ shenix --verbose=steps -c 'echo hello | wc -c'
[cached] echo hello
[todo] wc -c
6
```

## Semantics

* `a | b | c` registers one derivation per command (`nix derivation add`); each
  step reads the previous step's `$out/stdout` as stdin and depends on it via
  `inputDrvs`. The last one is built with `nix build`, so unchanged prefixes are
  reused from earlier runs.
* A non-zero exit of any step fails its build; nothing is linked and the shell
  returns 1.
* `< file` adds `file` to the store (or reuses it if it already is a store path,
  e.g. an earlier `>` result) and feeds it to the first step.
* `> file` symlinks `file` to the last step's `stdout`. Without `>`, stdout is
  printed.
* Arguments that look like relative paths (`./foo`, `dir/bar`) are detected:
  existing ones are copied into the step's sandbox, missing ones are treated as
  outputs (their parent directories are created), collected into
  `$out/files/…` and symlinked back into the working directory. Later steps naming the same path see the earlier step's version.
* Absolute arguments naming regular files on the host (`grep nix /etc/passwd`)
  are added to the store and the argument is rewritten to that store path, so
  the command sees the host's file rather than the sandbox's. Directories and
  devices (e.g. `/dev/null`) are left alone and resolve inside the sandbox.
* Builtins: `cd`, `exit`.
* Links point into the store but are not GC roots; `nix store gc` may remove
  their targets.

No Nix expressions are evaluated: derivations are written as JSON directly, so
no `--impure` is needed. Every nix call passes `--option substitute false`.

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
