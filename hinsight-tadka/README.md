# hinsight-tadka

Draws what [hinsight](../README.md) finds with [Tadka](https://hackage.haskell.org/package/tadka):

- a type mismatch is an error, with the expression underlined, the signature
  marked, and what GHC could not match as help;
- a typed hole is an error, with the wanted type and the ranked fits as notes;
- a pipeline joined by `.`, `$` or `>>=` is advice, with each stage's type as a
  note and the type of the whole chain on the chain.

```sh
cabal run hinsight-tadka-demo -- test/fixtures/TypeMismatch.hs
cabal run hinsight-tadka-demo -- --format narratable test/fixtures/Hole.hs
cabal run hinsight-tadka-demo -- --format json test/fixtures/Pipeline.hs
```

Run these from the repository root. `--format json` writes one JSON object per
diagnostic to standard output; the module graph and the count of errors
hinsight did not explain go to standard error so that standard output stays
JSON.

As a library:

The whole path from a file to drawn diagnostics is `analyse` in
[`app/Main.hs`](app/Main.hs), which CI builds. Its core is:

```haskell
result <- analyseFile (ghcInsight dir) file
src    <- namedSource path text      -- text of the file that was analysed
drawn  <- findings src analysis      -- analysis is the Right of result
mapM_ (Td.reportDiagnostic config) drawn
```

(`namedSource` and `findings` return `Either AdaptError`; the program shows the
handling.)

Every `Finding` is a Tadka `Diagnostic`, so any Tadka renderer works. The
conversion from GHC's line and column to Tadka's character offsets counts a tab
as GHC does; see `docs/decisions.md`, item 12.
