# Changelog

This project follows the [Haskell Package Versioning Policy](https://pvp.haskell.org/).
Until 1.0 the first two numbers are the major version: a change to an exported
signature raises the second.

## Unreleased

### Added

- `stress/`, a package (`hinsight-stress`) that runs hinsight over extreme
  inputs: 29 hand-written outlier files and 5 outlier projects, 13 generated
  extreme files, and generated projects of any size, as one package or several.
  It analyses every file at once under a time limit, repeats runs to catch
  differing counts, runs a file in all four modes at the same time, checks the
  counts against `expectations.txt`, and draws the findings with Tadka. CI runs
  it in the `stress` job; `stress/README.md` says how to run it.

### Changed

- `hinsight-tadka` and `hinsight-stress` now depend on `tadka >=3.0 && <3.1` (the freeze file pins 3.0.0.2). Tadka 3 hides its internals and makes `selectRenderer` take a resolved configuration; the package code needed no change and the test support code now passes `pureConfig`.
- Template Haskell splices, and anything else GHC runs while compiling, now run
  in GHC's external interpreter (`ghc-iserv`), a process of its own. A splice
  that crashes or loops no longer harms the calling program, two sessions no
  longer share GHC's runtime linker (so concurrent calls are safe and run in
  parallel), and the interpreter can be restricted with `-pgmi`. `ghc-iserv`
  must be in the `bin` folder beside GHC's library folder.
- `HInsight` re-exports `ghcInsight`, `ghcInsightIn`, `ghcDeep`, `ghcDeepIn`,
  `ghcRefactor`, `TypeText`, `DomainError`, the environment types,
  `renderAnalysis` and `renderHoleReport`; the examples and the command-line
  program import nothing else of the library.
- The use count of a hole fit now counts the places the source writes a name,
  read from the renamed program. A name GHC adds itself, such as the `>>=` of a
  `do` block, is no longer counted. Before, such a name was counted with the
  written ones, and the documentation said so.
- Moving a definition is refused when it uses a record field of its own module,
  as it already was for any other name of that module.
- Adding a name to a target module's export list that ends in a comma no longer
  writes two commas.
- The long functions of the Core, command-line, chain, verification and session
  modules are split into small ones; the output of every fixture and mode is
  unchanged.
- The package description, the README status and decision 23 describe what the
  library does and what was measured on musl.

### Removed from the public API

- The 13 GHC-facing modules `HInsight.Ghc.Bindings`, `ChangeType`, `Convert`,
  `Environment`, `Flow`, `Graph`, `HoleCapture`, `Holes`, `Messages`, `Move`,
  `Refactor`, `Trace` and `Uses` are no longer exposed. `HInsight.Ghc.Session`
  stays. The exposed modules are listed in `docs/api-modules.txt` and checked in
  CI.

### Added

- A manual workflow, `musl-build.yml`, that builds the demos on Alpine with the
  GMP recipe and checks them (`scripts/musl-build.sh`).
- A CI job that runs the tests with coverage, publishes the report and fails
  when the library's expressions used fall below the floor in
  `docs/coverage-floor.txt`.
- `withinSeconds` (`HInsight.Limit`): a time limit on every call of an
  `Insight`, `Deep` or `Refactor` handle, and `TimedOut` in `SessionError`.
- A CI job that builds the Haddock documentation, runs `cabal check` and builds
  and tests the source distribution.
- Tests of `withinSeconds` on all three handles (`LimitSpec`): each call of an
  `Insight`, `Deep` and `Refactor` is answered in time, stopped at the limit
  (at least one second) and told to stop, and an exception of the call reaches
  the caller.
- Tutorials (`docs/tutorial`) and the programs they use (`examples/`), built
  with everything else.
- `issues.md`: the open engineering items, each with evidence and the fix
  proposed.
- `SECURITY.md`, `CONTRIBUTING.md` and this file.

### Removed

- A stray file, `spike-musl.out`, that had been committed by mistake.

## 0.1.0.0

Not released. The library in this repository before the changelog began: type
mismatches, typed holes with ranked fits, the module graph, type flow, the trace,
splice and Core passes, and verified refactoring plans (extract, move, change
type); the Tadka and cabal packages. See `README.md` and `docs/decisions.md`.
