# 3. What GHC logged

An ordinary analysis reads GHC's diagnostics. Three more questions need GHC to
run again with a dump switched on, so they cost more and are asked for by name:

| Question | Demo flag | Library call | Cost |
|---|---|---|---|
| What did GHC try before it gave up on a type? | `--chains` | `chainsFor` | a second typecheck with GHC's trace on |
| What did each Template Haskell splice become? | `--splices` | `splicesFor` | a second typecheck with the splice dump on |
| What did the simplifier do? | `--core`, `--core --stg` | `coreOf` | compiles the file past the typechecker; with STG, its project imports too |

All three are fields of one record, `Deep m`, kept apart from `Insight m` so an
ordinary analysis keeps its meaning and its cost. They present what GHC printed.
Where hinsight could not read a line, the line is carried raw and counted, never
dropped.

The tutorials use `cabal run hinsight-demo --` from the repository root.

## Type flow, found in every analysis

A chain joined by `.`, `$` or `>>=` shows the type at each stage. This needs no
flag:

```sh
cabal run hinsight-demo -- test/fixtures/Pipeline.hs
```

```
type flow at 4:14: composition with (.)
  words      :: String -> [String]
  map length :: [[Char]] -> [Int]
  sum        :: [Int] -> Int
  as a whole: String -> Int
  context: in countWords, declared at 3:1 as String -> Int
```

Only the standard `(.)`, `($)` and `(>>=)` written infix are recognised.

## Chains: the steps before the error

`test/fixtures/ChainPair.hs`:

```haskell
pair :: a -> a -> [a]
pair x y = [x, y]

r :: [Int]
r = pair (1 :: Int) "x"
```

```sh
cabal run hinsight-demo -- --chains test/fixtures/ChainPair.hs
```

```
what GHC logged before it gave up at 7:21 (the records at that span and those that share a type variable with them):
  1. 7:5  instantiated result [] a_ay2[tau:0]
  2. 7:5  unify [] a_ay2[tau:0] with [] Int
  3. 7:5  unify a_ay2[tau:0] with Int
  ...
  7. 7:21  check actual String against expected a_ay2[tau:0]
  8. 7:21  unify String with a_ay2[tau:0]
  9. 7:21  variable a_ay2[tau:0] was already Int
  10. 7:21  unify String with Int
  11. 7:21  GHC deferred the nominal equality: String Int ...
  (9 records GHC logged here are not interpreted)
```

Read it as GHC's own story: the variable `a` was made at 7:5, became `Int` from the
first argument, and then the second argument `"x"` was checked against it and
failed. `a_ay2[tau:0]` is how GHC prints the variable: a name, then its level.
`--chains=whole` shows every record of the binding instead of those linked to
the error by a type variable.

The last line says `(9 records ... are not interpreted)`. That is the count of
records hinsight does not model. It is shown so the chain is never mistaken for
the whole trace.

A trace is a text format GHC does not promise to keep. When GHC is upgraded,
`sh scripts/check.sh fixtures` shows what changed (`docs/bump.md`).

## Splices: what the code became

```sh
cabal run hinsight-demo -- --splices test/fixtures/splices/Use.hs
```

```
8:6  expression splice
    source: litE (integerL 7)
    produced: 7
16:2  declaration splice
    source: mkConst "k1" 10
    produced:
      k1 :: Integer
      k1 = 10
```

Each splice has a position, a kind (expression, declaration, type or pattern;
any other word GHC prints is kept as it was), the source GHC printed and the code
it produced. Nested
splices GHC leaves pending are noted.

This **runs** the splices. See `SECURITY.md` before pointing it at code you did
not write.

## Core: what the simplifier did

```sh
cabal run hinsight-demo -- --core test/fixtures/core/Spec.hs
```

```
what GHC logged for the Core of this file (optimised): 2 sections, 27 rule firings
  4 x Class op + (BUILTIN)
  4 x fold/build (GHC.Internal.Base)
  ...
  1 x mymap/mymap (Spec)

==================== Specialise ====================
...
```

The first block counts rule firings, so you can see that a rule of your own
(`mymap/mymap`) fired. Then come the sections as GHC printed them. At `-O` the
report also lists the missed-specialisation warnings GHC itself gives, split into
those about the file and a count of those about its imports.

- `--core=unoptimised` shows the Core at `-O0`.
- `--core --stg` adds the STG. That needs a backend that writes an object file,
  so the file and its project imports are compiled in a temporary folder, which
  is removed. It costs several times a typecheck.
- Only the analysed file is simplified. Its dependencies are typechecked, so a rule
  that needs one of their unfoldings may not fire.

## From a program

```haskell
import HInsight
import HInsight.Ghc.Session (ghcDeep)

chains   <- chainsFor (ghcDeep dir) FollowingVariables file
splices  <- splicesFor (ghcDeep dir) file
core     <- coreOf (ghcDeep dir) (coreOnly Optimised) file
```

`app/Main.hs` is the complete example: it calls these three and prints each with
`renderChains`, `renderSplices` and `renderCore`. Each result is a plain value;
`renderChain`, `renderSplice` and `renderCore` are the text the demo prints, and
the pieces (`chainSteps`, `spliceResult`, `coreRules` and the rest) are exported
for a tool that draws its own.

## Where next

[Refactoring with a verified plan](04-refactoring.md).
