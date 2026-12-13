# 1. Your first analysis

You will run hinsight on a file that has a type error, read what it says, and
then get the same answer from a program. About ten minutes.

## What you need

- GHC **9.10.3**: `ghcup install ghc 9.10.3`. hinsight links the `ghc` library, so
  the compiler that reads your file must be exactly this one.
- This repository, built once: `cabal build all`.

If `ghc-9.10.3` is not on your path, set `HINSIGHT_GHC_LIBDIR` to the output of
`ghc-9.10.3 --print-libdir`.

## The file

`test/fixtures/TypeMismatch.hs`:

```haskell
module TypeMismatch (greeting) where

greeting :: String
greeting = length "hello"
```

`length` gives an `Int`; the signature says `String`. GHC rejects it. What
does GHC know about that, beyond the message?

## Run it

From the repository root:

```sh
cabal run hinsight-demo -- test/fixtures/TypeMismatch.hs
```

```
type mismatch at 4:12
  expected: String
    actual: Int
  could not match: Int with [Char]
  context: in greeting, declared at 3:1 as String
```

Each line is something GHC said or something read from your source:

| Line | Where it comes from |
|---|---|
| `type mismatch at 4:12` | the span GHC gave for the expression (line 4, column 12) |
| `expected` and `actual` | the two types GHC compared, as it printed them |
| `could not match` | the pair of sub-types at which they first differ; `String` is `[Char]`, so the difference is `Int` against a list |
| `context` | the binding the error is in and its signature, read from your parsed source |

Nothing here is a guess. If GHC has no more to say, the line is not shown.

A file with no problems says so:

```sh
cabal run hinsight-demo -- test/fixtures/Ok.hs
```

```
nothing to report: no type mismatches, typed holes or pipelines found
```

## The same, from a program

`examples/FirstAnalysis.hs` is the shortest useful program. Run it:

```sh
cabal run example-first-analysis -- test/fixtures/TypeMismatch.hs
```

```
type mismatches: 1
typed holes: 0
other diagnostics GHC gave that hinsight does not explain: 0
type mismatch at 4:12
  expected: String
    actual: Int
  could not match: Int with [Char]
  context: in greeting, declared at 3:1 as String
```

The heart of it is four lines:

```haskell
dir <- libDirOrDie
file <- fileOrDie path
result <- analyseFile (ghcInsight dir) file
analysis <- orDie renderError result
```

- `libDirOrDie` and `fileOrDie` (in `examples/Example/Setup.hs`) turn a path into
  the two validated values the library takes, `LibDir` and `SourceFile`. The
  library never searches for tools: the path of GHC's library folder is an
  argument.
- `ghcInsight dir` is the GHC-backed implementation of the `Insight` handle.
  `analyseFile` runs a fresh GHC session on the file.
- The result is `Either InsightError Analysis`. `renderError` turns the failure
  into text.

An `Analysis` is plain data. Its fields are lists: `analysisMismatches`,
`analysisHoles`, `analysisInstances`, `analysisSuggestions`, `analysisFlows`, a
module graph, and `analysisUnexplained`, a count. That last one matters: every
diagnostic GHC gives is either explained by a field or counted there, never
dropped. A file with only a scope error, for example, has no mismatch and
`analysisUnexplained` of 1.

## When it fails

Failures are values, not exceptions, and the messages say what to do:

```sh
cabal run example-first-analysis -- nothere.hs
```

```
the file to analyse does not exist: nothere.hs
```

```sh
HINSIGHT_GHC_LIBDIR=/nonexistent cabal run example-first-analysis -- test/fixtures/Ok.hs
```

```
the GHC library directory does not exist: /nonexistent
```

A file that imports a module of its own project that does not compile is
reported as that, and the file is not analysed against it.

## Where next

- [Typed holes](02-typed-holes.md): the other thing most people want from GHC.
- [Embedding hinsight](05-embedding.md) when you are building a tool on top.
