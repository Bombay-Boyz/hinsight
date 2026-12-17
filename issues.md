# Open issues

What stands between this repository and the standard it sets for itself, found by
reading the code and by running it. Each item gives the evidence, why it matters,
the fix proposed and how to tell it is done. Severity is about what a tool built
on the library would suffer, not about how hard the fix is.

"Fixed in this change" items are listed at the end so the reasoning stays on
record.

| ID | Severity | Item |
|---|---|---|
| I-02 | High | Analysing a file runs its code; the time limit exists, the worker process does not |
| I-03 | Medium | Every module is public (the facade itself is now complete) |
| I-04 | Medium | CI measures coverage but sets no threshold (the report job is added, not yet run) |
| I-05 | Medium | The musl recipe is unproven on the full build (the workflow is added, not yet run) |
| I-06 | Low | A position-less GHC error refuses the change; kept on purpose, now documented |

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
   restricted user or in a container, and survive its crash. A worker would also let analyses run in parallel again.
3. Interim, smaller: `withinSeconds` (`HInsight.Limit`) wraps each call of a
   handle in `System.Timeout.timeout` and reports `TimedOut`. Done in this
   change. It does not stop a splice stuck in a foreign call, and killing GHC
   mid-load may leave the process unusable, so the documentation says so beside
   it.

**Status.** Step 3 is done and checked on real GHC: a splice that never returns
is stopped at the limit and the next analysis in the same process succeeds, with
and without the threaded runtime. Step 1 is done. Step 2, the worker, is not;
that is what remains of this issue.

**Done when.** The time-limit case is met (`SpliceGhcSpec`). The issue closes when
the splice runs in a worker the parent can stop, restrict and survive.

---

## I-03 (Medium): Every module is public

**Evidence.** `hinsight.cabal` exposes all 45 modules, including
`HInsight.Trace.Clean`, `HInsight.Ghc.Convert` and `HInsight.Ghc.Bindings`. The
facade `HInsight` is complete (see "Fixed in this change"), so no program needs
any other module.

**Why it matters.** Anything exposed is API under the PVP, so an internal
refactor is a breaking change for anyone who imported one. The standard says a
public signature changes only behind a version bump and never as the side effect
of a refactor (0.11, 2.13).

**Proposed fix.** Move everything but the facade to an internal sub-library
(`visibility: private`) that the test suite also depends on, and add the exported
names to a checked-in list that CI compares, so a change to the public surface
shows in a diff. Not done here: the test suite imports about thirty internal
modules, and its files could not be compiled where this change was made, so the
move would have gone out unchecked.

**Done when.** The exposed module list is under ten and the API listing is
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

**Proposed fix.** Add jobs: `cabal haddock all`; `cabal check` in each package;
`cabal sdist`, unpack and build and test from the tarball; and a `hpc` coverage
run that publishes the report as an artifact (report first, add a threshold once
the baseline is known).

**Status.** The first three are now the `package` job in `ci.yml`. They could not
be run where they were written, so the first run may be red for a reason that is
a real finding (a file missing from the tarball, a metadata warning); fix what it
reports. The fourth is now the `coverage` job: it runs the test suite with
`--enable-coverage`, writes the per-module summary to the run's summary page and
uploads the HTML report. It has not run either. No threshold is set, because
none can be chosen before there is a baseline.

**Done when.** Both jobs pass, and a threshold is set from the first report.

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

**Status.** `musl-build.yml` and `scripts/musl-build.sh` are written to that
description: they build `hinsight-demo` and `hinsight-tadka-demo` with the
recipe, then check that `ldd` lists no `libgmp`, that each demo analyses a file,
and that `hinsight-demo` runs the splices of `Use.hs` and makes Core. They print
the size of each binary and fail if a check fails. They have not been run: the
recipe's dependencies (the Alpine packages, `cabal` from ghcup, the Hackage
packages) can only be tried on the runner.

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

**Decision.** Kept. `VerifiedPlan` means GHC accepted the result. A message GHC
gives with no place cannot be shown to be about another file, so letting it pass
as a note would let a rejected change through; refusing is the direction that
cannot do harm. The tests state the behaviour (`ChangeTypeSpec`: a position-less
error against the changed file refuses). The rule is now in `docs/decisions.md`,
item 21. If a real case turns up of a position-less error that blocks a good
change, GHC's own text for it will say what it is, and the rule can be narrowed
from that evidence, not from a guess.

**Done when.** Nothing further is planned; reopen it on such a case.

---

## Fixed in this change

| Item | What was wrong | Fix |
|---|---|---|
| I-01 | Two sessions loading compiled code at once (`splicesFor` twice, found with six concurrent calls) stopped the whole process with the runtime linker's "duplicate definition" error, which cannot be caught. | `HInsight.Ghc.Gate` runs one GHC session at a time in the process; every session starts through it. Six, twelve and twenty-four concurrent calls, splices among them, finish. Test added to `SpliceGhcSpec`. Decision 24. |
| I-07 | The Tadka README's library example was three lines of comments. | It quotes the core of `hinsight-tadka/app/Main.hs`, which CI builds, and says what the two functions return. |
| Facade | `HInsight` called itself the public API but lacked `ghcInsight`, `ghcDeep`, `ghcRefactor`, `TypeText`, `DomainError` and the environment types. | Added, with `renderAnalysis` and `renderHoleReport`. The examples and the command-line program now import only `HInsight` (and the toolchain finder). |
| Use counts | The count included variables GHC adds itself. Shown on `test/fixtures/uses/UsesDo.hs`: the fit `>>=` was "used 1" in a file that never writes it, because the `do` block adds one. | Counted from the renamed program, where only written names carry a source place. `>>=` is now 0; the counts of the existing fixtures (3, 0 and 2) are unchanged; constructors, record selectors and operators are covered by `UsesMisc.hs`. Decision 16 updated. |
| README examples | The "Use" examples had partial pattern matches (`let Right libDir = ...`), which the project's own `-Wincomplete-uni-patterns` warns on, no type signature, and placeholder paths. Nothing compiled them. | Replaced by `examples/`, built with everything else. |
| No tutorial | Reference documents only. | Five tutorials, each with a program that ran against the fixtures. |
| Stale statements | README said a musl build "was not tested"; decision 23 said the same; the package synopsis mentioned only mismatches and holes. | Updated from the measured results; description rewritten. |
| Missing project files | No changelog, contributing guide or security note; no homepage, bug-report or source-repository fields; documents not shipped. | Added `CHANGELOG.md`, `CONTRIBUTING.md`, `SECURITY.md`; cabal metadata; documents listed in `extra-doc-files`. |
| Moves | A definition using a record field of its own module was not refused as it should have been; an export list ending in a comma gained a second comma. | Fixed earlier (commits 438a737, ecfd0cf); recorded here. |

## What this review did not do

- It did not run the test suite: there is no hspec here. CI is the evidence for
  the tests, and the new spec cases of this change (use counts, concurrent
  splices) have not run; the concurrent-splice test was type-checked against a
  stand-in for hspec, and the same scenario was run as a program.
- It did not run HLint, Ormolu or weeder on the new files. The new Haskell
  compiles under `-Wall -Werror` and the project's warning flags on GHC 9.10.2,
  not 9.10.3.
- It did not read every line of every module. It read the session, verification,
  move and use-count code and the packaging in full, and measured the rest by
  running it.
