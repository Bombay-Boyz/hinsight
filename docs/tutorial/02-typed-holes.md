# 2. Typed holes

Write `_` where an expression should be, and GHC lists names that would fit. You
will see how hinsight orders those names, and put one in the hole.

## A file with a hole

`test/fixtures/Hole.hs`:

```haskell
module Hole (double) where

double :: Int -> Int
double x = _ + x
```

```sh
cabal run hinsight-demo -- test/fixtures/Hole.hs
```

```
typed hole _ at 4:12, wanted type: Int
  fits, best first:
    x :: Int  [local]
    maxBound :: forall a. Bounded a => a  [imported, used 0 in expressions of this file, counted by hinsight]
    minBound :: forall a. Bounded a => a  [imported, used 0 in expressions of this file, counted by hinsight]
```

## How the fits are ordered

The order is fixed and every fact it uses is shown:

1. Fits that need **fewer new holes** first. A fit like `foldr` needs more
   arguments, and each one becomes a hole of its own.
2. **Local before imported.** `x` is a variable of the function.
3. Fewer new hole types, then the name, the type and the other facts shown, so
   the order never depends on the order GHC happened to list them in.
4. Last of all, the **use count**: how many times your file writes the name in
   an expression. This only separates fits that are otherwise equal.

The use count is the one number in the output that GHC does not give. hinsight
counts it itself, so the report says `counted by hinsight`. It counts what your
source writes, not what GHC adds: a `do` block uses `>>=` without your writing
it, and that does not count. Only names defined at module level are counted; a
local name has no count.

```sh
cabal run hinsight-demo -- test/fixtures/HoleVariable.hs
```

```
typed hole _ at 4:8, wanted type: [a] -> [a]
  fits, best first:
    k :: [a] -> [a]  [local]
    cycle :: forall a. HasCallStack => [a] -> [a]  [imported, used 0 in expressions of this file, counted by hinsight]
    id :: forall a. a -> a  [imported, used 0 in expressions of this file, counted by hinsight]
    init :: forall a. HasCallStack => [a] -> [a]  [imported, used 0 in expressions of this file, counted by hinsight]
    mempty :: forall a. Monoid a => a  [imported, used 0 in expressions of this file, counted by hinsight]
    reverse :: forall a. [a] -> [a]  [imported, used 1 in expressions of this file, counted by hinsight]
    tail :: forall a. HasCallStack => [a] -> [a]  [imported, used 0 in expressions of this file, counted by hinsight]
```

Here `reverse` is used once in the file (in `k xs = _ (reverse xs)`) and the
fits are otherwise alphabetical, so the count is not what orders them. It would
decide between two fits that match in every other way.

## Put a fit in the hole

`examples/AcceptFit.hs` takes the first hole and its first (best) fit and builds
the edit that replaces the hole with it. It changes nothing on disk.

```sh
cabal run example-accept-fit -- test/fixtures/Hole.hs
```

```haskell
module Hole (double) where

double :: Int -> Int
double x = x + x
```

The steps, in the program:

```haskell
edit <- orDie renderDomainError (acceptFit file hole fit)
edits <- orDie renderDomainError (mkEditSet [edit])
changed <- orDie renderEditError (applyEditSet (const (Just original)) edits)
```

- `acceptFit` gives an `Edit`: a file, a span and the replacement text. It
  spells the name the way your file would write it. A fit imported only
  qualified gets its alias (`M.lookup`), and an operator is written in
  parentheses (`(+)`), since a hole is always an expression. A fit that needs new holes is written as an application
  to that many holes, in parentheses, so the result still typechecks.
- `mkEditSet` checks that a set of edits does not overlap.
- `applyEditSet` applies them to text you supply. hinsight never writes your
  files; you decide whether to.

Spans and columns follow GHC's counting, where a tab advances to the next
multiple of eight. `HInsight.Edit` is the one place that does the arithmetic.

## Where next

[What GHC logged](03-what-ghc-logged.md): the unification steps behind an error,
the code a splice produced, and the simplifier's Core.
