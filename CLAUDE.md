# shenix

A shell (Haskell, built with haskell-flake) where every pipeline step is a Nix
derivation and a script is realised by a single `nix build`. See README.md for
the user-facing semantics.

## Hard rules

- **Never compute Nix store paths, derivation paths or output paths in
  shenix.** No reimplementing `hashDerivationModulo`, `makeStorePath` or
  similar. Paths always come from Nix.
- **Never read `.drv` files or other store internals directly.** Obtain
  everything through `nix` commands (`nix derivation add` / `show`,
  `nix build`, `nix path-info`, ...).
- Registering identical derivations more than once is acceptable; don't add
  caches just to avoid duplicate `nix derivation add` calls.
- Every `nix` invocation passes `--option substitute false` (see
  `Shenix.Nix.nixArgs`); a custom store comes from `SHENIX_STORE`.
- No Nix expression evaluation and no `--impure`: derivations are written as
  JSON and registered with `nix derivation add`.

## Working on it

- Dev shell: `nix develop` (GHC, cabal, hlint, fourmolu, pinned nix and nom).
- Fast loop: `nix develop -c cabal test`, `nix develop -c cabal build exe:shenix`.
- Everything CI runs: `nix flake check` (build, unit tests, hlint, fourmolu),
  then `nix build .#default .#test-tools` and
  `nix develop -c test/integration.sh ./result/bin/shenix "$(readlink -f result-1)"`.
- Format and lint before committing: `fourmolu -i app src test`, `hlint app src test`.
- Conventions: short functions, explicit data types (records, sum types, newtypes),
  no partial functions, `-Wall -Werror`. Commit as you go.

## Module map (src/Shenix)

- `Parser` (tokens with offsets, statements, located errors) → `Syntax` → `Expand`
  (for unrolling, braces, variables) → `Line`s.
- `Interp`: a `StateT World` fold over lines; `World` tracks the last writer of
  each file, pending steps and prints. Interpretation never waits for Nix:
  each step is registered by a background job (`Pending`) that first waits for
  the steps it reads from, then runs `nix derivation add`/`show` under a limit
  of 8 concurrent jobs (`Config.configJobs`). `finish` awaits them in order.
- `Plan` (per-pipeline steps, marked reads/writes), `Builder` (sandbox bash
  script), `Derivation` (JSON), `Run` (registration, root/group derivations,
  build, delivery), `Nix` (CLI invocations), `DryRun` (dependency tree).
- `Resolve` (tools from PATH or a linkFarm), `Import` (files into the store),
  `Link`, `Progress`/`Verbosity` (diagnostics), `Repl`, `Config`, `Error`.
