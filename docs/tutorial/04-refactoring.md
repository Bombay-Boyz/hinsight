# 4. Refactoring with a verified plan

hinsight plans three refactorings and never writes a file:

| Refactoring | Handle field | What it does |
|---|---|---|
| Extract | `extractFunction` | puts an expression in a new top-level function and calls it |
| Move | `moveDefinition` | moves a top-level definition, with its signature and the imports it needs, to another module |
| Change type | `changeType` | gives a binding the type you write, in its signature or a new one |

All three return `Either InsightError VerifiedPlan`. A `VerifiedPlan` exists only
when **GHC has compiled the result** with the edits applied in memory. Nothing
else can build one, so a plan in your hands has passed that check.

What the check does not prove: that behaviour is the same. Extracting an
expression can lose sharing of a repeated subexpression. The tests of what
GHC rejects are GHC's, not hinsight's.

`examples/Refactor.hs` runs all three. Run it from the repository root.

## Extract

`test/fixtures/refactor/Extract.hs` has, on line 4:

```haskell
f k n = let m = n * 2 in (m + k) * (m + k)
```

Select `n * 2`, columns 17 to 22 on line 4, and call the new function `twice`:

```sh
cabal run example-refactor -- extract test/fixtures/refactor/Extract.hs 4 17 4 22 twice
```

```haskell
module Extract (f, g) where

f :: Int -> Int -> Int
f k n = let m = twice n in (m + k) * (m + k)

twice :: forall {a}. Num a => a -> a
twice n =
  n * 2

g :: Int -> Int
g x = x + 1
```

The selection is the span `[from, to)`: the start column is included and the end
column is not. The signature is the one GHC infers; if GHC gives none, or
rejects the one it gave, the plan has no signature and a note says so.

The variables the selection uses become the parameters, in the order they are
first used.

## Move

```sh
cabal run example-refactor -- move test/fixtures/move/A.hs test/fixtures/move/B.hs moved
```

`A` loses `moved`; `B` gains the definition, its signature and comment, and the
imports it needs. Because `A` still exports `moved`, `A` now imports it from `B`
and `B`'s export list gains it. Had `A` neither used nor exported it, no import
back would be added. An import `A` no longer needs is removed, as GHC's own
unused-import warning says. The output is both files as the plan leaves them.

Files you pass after the two are **checked but not edited**. What GHC still
rejects in them comes back as notes, with GHC's message and position:

```sh
cabal run example-refactor -- move test/fixtures/move/NoList.hs test/fixtures/move/B.hs moved test/fixtures/move/Caller.hs
```

```
note: GHC reports a place still to fix: test/fixtures/move/Caller.hs:3:16: Module `NoList' does not export `moved'.
--- test/fixtures/move/B.hs
...
```

hinsight tells you where; it does not guess a fix for code it was not asked to
change.

## A refusal says why

```sh
cabal run example-refactor -- move test/fixtures/move/Uses.hs test/fixtures/move/B.hs twice
```

```
the definition uses double, defined in its own module; moving it would need a cyclic import
```

Moves are also refused for a definition whose signature is shared with others
(`a, b :: Int`) or is not directly above it, one that a pragma or annotation
mentions, a target that already defines the name, a target that is the source
itself, and a move that would make the two modules import each other. In that last case the refusal is GHC's
own message, because GHC found the cycle when it compiled the result.

## Change type

```sh
cabal run example-refactor -- retype test/fixtures/changetype/A.hs count "Integer -> Integer" test/fixtures/changetype/B.hs test/fixtures/changetype/C.hs
```

```
note: GHC reports a place still to fix: test/fixtures/changetype/B.hs:6:8: * Couldn't match expected type `Int' with actual type `Integer' ...
note: GHC reports a place still to fix: test/fixtures/changetype/C.hs:7:15: * Couldn't match expected type `Int' with actual type `Integer' ...
--- test/fixtures/changetype/A.hs
module A (count, bare, many) where

count :: Integer -> Integer
count n = n + 1
...
```

The type change is made in `A`; the two callers it breaks come back as notes,
which is what you want to know before you do it. A type GHC rejects in `A` itself
refuses the change, with GHC's message:

```sh
cabal run example-refactor -- retype test/fixtures/changetype/A.hs count "Bool"
```

```
GHC rejected the result of the refactoring: * Couldn't match expected type `Bool' with actual type `t0 -> t0' * The equation for `count' has one visible argument, but its type `Bool' has none
```

## Writing the plan yourself

`report` at the end of `examples/Refactor.hs` is the whole of "apply a plan":

```haskell
texts <- traverse (\f -> (,) f <$> TIO.readFile (sourceFilePath f)) files
changed <- orDie renderEditError (applyEditSet (`lookup` texts) (planEdits plan))
```

`planEdits` is an `EditSet`: edits to one or more files that are checked not to
overlap. `applyEditSet` takes a function from a file to its text and returns the
new text of every file the plan changes. Writing it back, or showing it as a diff
in an editor, is yours to decide.

## Where next

[Embedding hinsight](05-embedding.md).
