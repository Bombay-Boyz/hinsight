# 5. Embedding hinsight

For someone building a tool on top: an editor, a language server, a command-line
program, a test. What you depend on, how to test without GHC, how to give it a
project's own flags, and what to avoid doing at once.

## What you depend on

Three handles, each a record of functions over an effect `m`:

| Handle | Fields | GHC-backed value |
|---|---|---|
| `Insight m` | `analyseFile` | `ghcInsight libDir :: Insight IO` |
| `Deep m` | `chainsFor`, `splicesFor`, `coreOf` | `ghcDeep libDir :: Deep IO` |
| `Refactor m` | `extractFunction`, `moveDefinition`, `changeType` | `ghcRefactor libDir :: Refactor IO` |

Your code takes the handle as an argument. It does not import GHC.

```haskell
problems :: (Monad m) => Insight m -> SourceFile -> m (Either InsightError Int)
```

The GHC-backed values (`ghcInsight` and its siblings) are exported by `HInsight` too. The `ghc` library is a
dependency of the package either way; what the handle gives you is a seam.

## Test without GHC

`examples/StandIn.hs` does it:

```haskell
canned :: Insight Identity
canned = Insight {analyseFile = \_ -> Identity (Right emptyAnalysis {analysisUnexplained = 2})}
```

```sh
cabal run example-stand-in
```

`problems` runs over `Identity` with no compiler, in microseconds. Because
`Analysis` is plain data with a closed set of fields, a stand-in can return any
analysis a test needs, and adding a kind of finding to the library is a compile
error at every place that builds one.

## Errors are values

Every function returns `Either InsightError _`, and the set of errors is closed
(`HInsight.Error`). The families:

- `SessionFailure`: the machine, not your code: GHC's library folder or the file is
  missing, GHC threw. The message names the path.
- `EnvironmentFailure`: the project's flags were not usable (below).
- `RefactorFailure`: a refactoring was refused, with the reason, or GHC's own
  message when GHC rejected the result.
- `DomainFailure`: a value you built was invalid (an empty path, a line below 1).
- `ExtractionFailure` and `TraceFailure`: GHC gave data hinsight cannot map onto a
  value, or a trace it cannot use. Each says what it could not read.

`renderError` turns any of them into a sentence. Do not parse that text; match on
the constructor.

## A project's own flags

By default a file is analysed with the source folder worked out from its module
header, and imports from packages must be installed. To analyse a file in the
environment cabal builds it in (its extensions, flags and packages), use the
`hinsight-cabal` package: it asks cabal, through hie-bios, how the file's
component is compiled and returns an `Environment` for `ghcInsightIn`. The report
says which flags were left out of the session and why. See
`docs/phase-environment.md`.

## Drawing the findings

hinsight itself draws nothing: `renderAnalysis` and the `render...` functions are
plain text. `hinsight-tadka` turns an analysis into Tadka diagnostics, which can
be drawn as annotated source, read aloud by a screen reader or emitted as JSON
(`hinsight-tadka/README.md`).

## What not to do at once

Each analysis starts a fresh GHC session, so a call is correct and not fast. Two
things follow.

**Threads.** Any call can be made from any thread, and calls run in parallel.
GHC runs a Template Haskell splice in an interpreter, and by default that is
inside your process, where all sessions share one runtime linker: two sessions
loading the same module at once stopped a test program with

```
GHC runtime linker: fatal error: I found a duplicate definition for symbol
   Lib_zdtrModule_closure
```

which a caller cannot catch. hinsight therefore has GHC run splices in its
external interpreter, a process of its own (`ghc-iserv`) that each session starts
and stops. Thirty calls at once, with splices, Core with STG, chains and plain
analyses among them, finish with no failure (`test/HInsight/SpliceGhcSpec.hs` runs
four splice analyses at once). This needs `ghc-iserv` in the `bin` folder beside
GHC's library folder, which GHC's own installers provide.

**Trust and time.** Typechecking runs Template Haskell. A file can run code when
it is analysed. That code runs in the interpreter process, as the same user as
your program, and a splice may never return. Give the handle a limit and a call
that runs past it gives `TimedOut`, and its interpreter process is stopped:

```haskell
let insight = withinSeconds 30 (ghcInsight dir)
```

A splice that loops without allocating is stopped too (`Spin.hs` in the splice
fixtures). The limit counts from the call.

To restrict what a splice may do, give GHC a wrapper for the interpreter with the
flag `-pgmi<path>` in the environment's flags (`ghcInsightIn`). GHC adds the
interpreter's flavour to that name (`-dyn`, `-prof`), so the wrapper needs a copy
under each name; each runs the real `ghc-iserv<flavour>` with the arguments it
was given, after setting up whatever restriction you want (a memory limit with
`ulimit`, a sandbox such as `bwrap` or `nsjail`, a container). A test runs
splices through such a wrapper and checks that it was used
(`GhcEnvironmentSpec`). hinsight does not choose a sandbox for you: which one
exists depends on the system.

## What is stable

The facade `HInsight` is the public API: the handles that run GHC (`ghcInsight`,
`ghcDeep`, `ghcRefactor` and the `...In` forms that take an `Environment`), the
values they take and give back, and the errors. The other modules are
implementation. They are still exposed by the package (`issues.md`, I-03), so
import only `HInsight`; a change to anything else is not a version bump. Finding
the GHC library folder is in `hinsight-toolchain` (`findGhcLibDir`).
