# Contributing

The code follows `ENGINEERING_STANDARD.md`. Read its section 0 (principles) and
the parts for what you change; `docs/decisions.md` lists the deliberate
departures and why.

## Set up

hinsight needs GHC **9.10.3** exactly (`ghcup install ghc 9.10.3`).
`cabal.project` pins it. From the repository root:

```sh
cabal build all
cabal test all
```

The tests that run a real GHC ask `ghc-9.10.3` for its library folder; set
`HINSIGHT_GHC_LIBDIR` to use another installation.

## Before you open a pull request

These run on every push; run them first and nothing surprises you:

| Check | Command |
|---|---|
| build with warnings as errors, tests | `cabal build all && cabal test all` |
| lint (the standard's bans are errors) | `hlint src test bench app examples toolchain hinsight-tadka hinsight-cabal` |
| format (fixtures excluded: their line numbers are asserted) | `ormolu --mode check $(find src test bench app examples toolchain hinsight-tadka hinsight-cabal -name '*.hs' -not -path 'test/fixtures/*')` |
| dead code | `sh scripts/check.sh dead` |
| public modules (a new module goes under `other-modules` unless it is meant to be API; then `sh scripts/check-api.sh --write`) | `sh scripts/check-api.sh` |
| coverage floor (the library's expressions used by the tests; see `docs/coverage-floor.txt`) | the `coverage` job in CI |
| benchmark | `cabal bench hinsight-bench` |

Tool versions are pinned in `.github/workflows/ci.yml`.

## What a change needs

- **A test for every invariant** it adds or changes, and for the outliers
  (Standard 5.4 and 5.5). A fix starts with a test that fails without it.
- **A real-GHC test** for anything that reads what GHC says. Pure planners get
  property tests where an invariant can be stated.
- **No inference of its own.** Findings present what GHC or an existing tool says.
  A count hinsight makes itself must be exact, shown, and labelled
  (`docs/decisions.md`, item 16).
- **A decision record** in `docs/decisions.md` for a departure from the
  standard or a choice that someone will later ask about.
- **Documentation**: the README and the tutorial that mention the behaviour, and
  a line in `CHANGELOG.md`. A tutorial program in `examples/` is built by CI, so
  a signature change that breaks it fails the build; fix the tutorial, not the
  check.
- **A public signature change** only behind a version bump (Standard 0.11,
  2.13).

## Fixtures and GHC releases

Some readers parse text that GHC does not promise to keep. `sh scripts/check.sh
fixtures` compares what GHC prints now with the committed captures;
`docs/bump.md` is the procedure for moving the GHC pin.

## Reporting a problem

Open an issue. For something that could harm a user of the library (see
`SECURITY.md`), do not put details in a public issue.
