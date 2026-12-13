# Open issues

What stands between this repository and the standard it sets for itself, found by
reading the code and by running it. Each item gives the evidence, why it matters,
the fix proposed and how to tell it is done. Severity is about what a tool built
on the library would suffer, not about how hard the fix is.

"Fixed in this change" items are listed at the end so the reasoning stays on
record.

| ID | Severity | Item |
|---|---|---|
| I-01 | High | Two passes that load compiled code can stop the whole process when run at once |
| I-02 | High | Analysing a file runs its code, and no analysis can be bounded or cancelled |
| I-03 | Medium | The public API is not the facade it says it is, and every module is public |
| I-04 | Medium | CI does not check the documentation build, the package metadata, the source distribution or coverage |
| I-05 | Medium | The musl recipe is measured only on a test program |
| I-06 | Low | A GHC error with no source position is attributed to the file being changed |
| I-07 | Low | The Tadka README's library example is a comment, not code |

---

## I-01 (High): Two passes that load compiled code can stop the whole process when run at once

**Evidence.** A program started six analyses at once on four capabilities: two
`splicesFor` calls on `test/fixtures/splices/Use.hs` and four `analyseFile` calls.
The process stopped:

```
GHC runtime linker: fatal error: I found a duplicate definition for symbol
   Lib_zdtrModule_closure
whilst processing object file
   /tmp/ghc1016_0/ghc_4.o
The symbol was previously defined in
   /tmp/ghc1016_1/ghc_5.o
conc: loadObj "/tmp/ghc1016_0/ghc_4.o": failed
```

Twelve plain `analyseFile` calls at once, three times, gave identical output every
time, so the typecheck-only analysis is safe. One `splicesFor` alone is safe.

**Why it matters.** GHC's runtime linker is shared by the whole process. Two
sessions that each load an object file defining the same symbol collide, and the
linker's response is to end the process: it is not an exception, so
`catchSession` cannot turn it into an `InsightError`. A language server or editor
that analyses two open files at once will meet this on the first file that uses
Template Haskell. The library's own notes say it "may be used from several
threads" (`docs/phase-environment.md`, 3.3) and the standard calls global state
a hazard (1.8); nothing tests or states the limit. Affected: `splicesFor`, and
`coreOf` with STG (both load object code). Not tested: `analyseFile` on a file
whose splices load code.

**Proposed fix.**

1. State the limit (done in this change: README and tutorial 5).
2. Make the library serialise what GHC cannot run twice. Add
   `newGhcSession :: LibDir -> IO GhcSession` that creates the lock, and
   `sessionInsight`, `sessionDeep` and `sessionRefactor` that return handles
   whose object-loading passes take it. A lock held by a value the caller creates
   is not global state, and the global one is the process's own. Keep `ghcInsight`
   and friends, documented as not serialised, and deprecate them at the next
   major version (Standard 0.11, 2.13).
3. The better answer is I-02's worker process: each loading pass in a child
   process has its own linker, so they can run at once, and a crash or a hang
   costs one worker.

**Done when.** A real-GHC test starts N threads (`-threaded -N4`) running
`splicesFor`, `coreOf` with STG and `analyseFile` on fixtures that use splices,
and every result equals the sequential result; the test is in the suite and runs
in CI. Today's program for it is twenty lines.

---

## I-02 (High): Analysing a file runs its code, and no analysis can be bounded or cancelled

**Evidence.**

1. A file whose splice is `runIO (writeFile "/tmp/hinsight-ran-this" ...)` was
   analysed with the demo's default mode. The report was "nothing to report", and
   `/tmp/hinsight-ran-this` existed with the splice's text in it.
2. A file whose splice is `runIO (forever (threadDelay 1000000))` was analysed
   with a 20 second limit from outside. It never returned; the outside limit
   ended it, and the demo's last words were `GHC threw while analysing Hang.hs:
   signal: 15`.
3. No handle takes a time limit, and none can be cancelled from inside.

**Why it matters.** To typecheck Template Haskell GHC must run it. An editor
opens files from many places. Without a documented trust boundary a user cannot
know that opening a file can run code, and without a bound one file can hold an
analysis, and a thread, forever. The standard asks for explicit resource bounds
and for adversarial input at a trust boundary (2.4); the bound exists for
recursion and not for time.

**Proposed fix.**

1. Document the boundary (done in this change: `SECURITY.md`, README, tutorial
   5).
2. Run each analysis that can run user code in a **worker process** (the helper
   `docs/decisions.md` item 23 deferred; the protocol is a request and a reply of
   the existing plain data types, which have `Show` and `Eq` instances already).
   The parent can then give the worker a time limit, stop it, run it as a
   restricted user or in a container, and survive its crash. This also fixes I-01.
3. Interim, smaller: a `ghcInsightWithin :: Int -> ...` that wraps the call in
   `System.Timeout.timeout` and reports a typed `Timeout` error. It does not stop
   a splice stuck in a foreign call, and killing GHC's linker mid-load may leave
   the process unusable, so say so beside it. Worth doing only if the worker is
   far off.

**Done when.** A fixture whose splice never returns yields `Left (SessionFailure
Timeout)` within the bound, and the next analysis in the same process succeeds.

---

## I-03 (Medium): The public API is not the facade it says it is, and every module is public

**Evidence.**

- `HInsight` says "This facade is the public API", but a program that analyses a
  file also needs `ghcInsight` (`HInsight.Ghc.Session`), and one that changes a
  type needs `mkTypeText` (`HInsight.TypeText`) and `renderDomainError`
  (`HInsight.Error`). All four programs in `examples/` import from outside the
  facade. Compiling the first README example against the facade fails on
  `ghcInsight`.
- `hinsight.cabal` exposes all 44 modules, including `HInsight.Trace.Clean`,
  `HInsight.Ghc.Convert` and `HInsight.Ghc.Bindings`.

**Why it matters.** Anything exposed is API under the PVP, so an internal
refactor (the long-function splits of this change touch five modules) is a
breaking change for anyone who imported one. The standard says a public
signature changes only behind a version bump and never as the side effect of a
refactor (0.11, 2.13); with 44 public modules that promise cannot be kept.

**Proposed fix.** Make the facade complete: re-export `ghcInsight`, `ghcDeep`,
`ghcRefactor` (and the `...In` forms), `TypeText` with `mkTypeText`,
`DomainError` with `renderDomainError`, and the library-folder finder.
Move everything else to an internal sub-library (`visibility: private`) that the
test suite also depends on, and keep exposed only the facade and the modules
that are meant to be extended (`HInsight.Ghc.Session`, `HInsight.Edit`). Add the
exported names to a checked-in list that CI compares, so a change to the public
surface shows in a diff.

**Done when.** Every `examples/` program imports only `HInsight` (and the
toolchain finder), the exposed module list is under ten, and the API listing is
checked in CI.

---

## I-04 (Medium): CI does not check the documentation build, the package metadata, the source distribution or coverage

**Evidence.** `.github/workflows/ci.yml` builds, tests, benchmarks, runs weeder,
HLint and Ormolu. It does not run `cabal haddock`, `cabal check`, or build and
test from `cabal sdist`, and it measures no coverage. Hackage-facing metadata
(homepage, bug reports, source repository, the documents shipped) was missing
until this change.

**Why it matters.** Haddock comments are the API documentation; a malformed one
is found only by a reader. A source distribution that lacks a file the tests
read fails only for the person who downloads it. "Tested" is a claim the
standard wants a mechanical check behind (2.8), and nothing measures how much of
the code the tests reach.

**Proposed fix.** Add jobs: `cabal haddock all` with warnings as errors;
`cabal check` in each package; `cabal sdist all`, unpack and run
`cabal build all && cabal test all` from the tarball; and a `hpc` coverage run
that publishes the report as an artifact (report first, add a threshold once the
baseline is known). I did not add them in this change, because I could not run
`cabal check` or `cabal haddock` here and a red CI for a reason I had not seen
would help no one.

**Done when.** The four jobs run on every push and the sdist job passes.

---

## I-05 (Medium): The musl recipe is measured only on a test program

**Evidence.** The manual workflow `musl-spike.yml` runs `scripts/spike-link.sh`,
which links a 30-line program against the `ghc` library. Result: dynamic builds
run splices; a fully static build cannot (`docs/decisions.md`, item 23); linking
GMP's archive with the shared GMP hidden and `-optl-Wl,--export-dynamic` needs no
`libgmp` at run time and still runs a splice. The full library and demo were not
built that way.

**Why it matters.** The size cost (148 MB against 121 MB) and any symbol clash
only show on the real program, and a recipe nobody has run on it is a guess.

**Proposed fix.** A manual workflow `musl-build.yml` that, on Alpine, installs
`gmp-dev`, hides `libgmp.so`, builds `hinsight-demo` and `hinsight-tadka-demo`
with the flags, runs them on the splice and Core fixtures, checks `ldd` shows no
`libgmp`, and uploads the binaries and their sizes.

**Done when.** The workflow is green and its sizes are in `docs/decisions.md`,
item 23.

---

## I-06 (Low): A GHC error with no source position is attributed to the file being changed

**Evidence.** By reading, not by a failing test: `diagnosedMove` in
`src/HInsight/Ghc/Session.hs` gives a diagnostic with no source span the changed
file as its file and no position. `deferredVerdict` in
`src/HInsight/Refactor/Verify.hs` refuses a change when any error belongs to the
changed file. So a position-less error that really belongs to another file
(a package or link-level message) refuses the change instead of becoming a note.
No test exercises it.

**Why it matters.** The documented rule is that an error in the changed file
refuses the change and an error elsewhere is a note. This case breaks the rule
in the cautious direction, and it says so only in a code comment, not in the
documentation.

**Proposed fix.** Give `Diagnostic` a third state for "GHC gave no place", and
treat it as a note unless GHC reports no error in the changed file and still
rejects the result. Add a fixture that produces such an error in a watched file.

**Done when.** The fixture yields a plan with a note, and `docs/decisions.md`,
item 20 or 21, states the rule.

---

## I-07 (Low): The Tadka README's library example is a comment, not code

**Evidence.** `hinsight-tadka/README.md` shows its library use as imports and
comment lines (`-- Right src = namedSource path text`). It is not compiled, so
it can drift. The same was true of the main README's examples, which did not
compile cleanly (below).

**Proposed fix.** Add a `hinsight-tadka` example program, built by CI like the
ones in `examples/`, and make the README quote it.

---

## Fixed in this change

| Item | What was wrong | Fix |
|---|---|---|
| Use counts | The count included variables GHC adds itself. Shown on `test/fixtures/uses/UsesDo.hs`: the fit `>>=` was "used 1" in a file that never writes it, because the `do` block adds one. | Counted from the renamed program, where only written names carry a source place. `>>=` is now 0; the counts of the existing fixtures (3, 0 and 2) are unchanged; constructors, record selectors and operators are covered by `UsesMisc.hs`. Decision 16 updated. |
| README examples | The "Use" examples had partial pattern matches (`let Right libDir = ...`), which the project's own `-Wincomplete-uni-patterns` warns on, no type signature, and placeholder paths. Nothing compiled them. | Replaced by `examples/`, built with everything else. |
| No tutorial | Reference documents only. | Five tutorials, each with a program that ran against the fixtures. |
| Stale statements | README said a musl build "was not tested"; decision 23 said the same; the package synopsis mentioned only mismatches and holes. | Updated from the measured results; description rewritten. |
| Missing project files | No changelog, contributing guide or security note; no homepage, bug-report or source-repository fields; documents not shipped. | Added `CHANGELOG.md`, `CONTRIBUTING.md`, `SECURITY.md`; cabal metadata; documents listed in `extra-doc-files`. |
| Moves | A definition using a record field of its own module was not refused as it should have been; an export list ending in a comma gained a second comma. | Fixed earlier (commits 438a737, ecfd0cf); recorded here. |

## What this review did not do

- It did not run the test suite: there is no hspec here. CI is the evidence for
  the tests, and the new spec cases of this change have not run.
- It did not run HLint, Ormolu or weeder on the new files. The new Haskell
  compiles under `-Wall -Werror` and the project's warning flags on GHC 9.10.2,
  not 9.10.3.
- It did not read every line of every module. It read the session, verification,
  move and use-count code and the packaging in full, and measured the rest by
  running it.
