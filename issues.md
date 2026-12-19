# Open issues

What stands between this repository and the standard it sets for itself, found by
reading the code and by running it. Each item gives the evidence, why it matters,
the fix proposed and how to tell it is done. Severity is about what a tool built
on the library would suffer, not about how hard the fix is.

"Fixed in this change" items are listed at the end so the reasoning stays on
record.

| ID | Severity | Item |
|---|---|---|
| I-03 | Medium | Every module is public (the facade itself is now complete) |
| I-04 | Medium | CI measures coverage but sets no threshold (the report job is added, not yet run) |
| I-06 | Low | A position-less GHC error refuses the change; kept on purpose, now documented |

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

**Evidence, continued.** "No program needs any other module" was too strong. The
sibling packages `hinsight-tadka` and `hinsight-cabal` import about twenty-five
of the modules (`Analysis`, `Hole`, `Flow`, `Context`, `Splice`, `Chain`, `Core`,
`Environment`, `Source`, `Error` and others), because they build on the result
types. The facade exports the handles and the main values, not every result
type.

**Proposed fix.** Two libraries in `hinsight.cabal`: a private one
(`visibility: private`) with every module, and the public one with the facade
(moved to its own folder) and a `reexported-modules` list naming exactly the
modules the sibling packages and callers need. The test suite depends on the
private library as well. The list becomes the public surface, in one place, and
CI compares the exported names with a checked-in listing so a change to it shows
in a diff.

**Not done here, and why.** It restructures three cabal files and the way
Haddock, the source distribution and weeder see the package, and none of that can
run where this change was made (no cabal). A mistake in one line would break the
build of all three packages. It is a change to make with one CI run in hand, as
its own patch.

**Done when.** The public modules are the facade and the listed re-exports, and the API listing is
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
| I-02 | Analysing a file ran its splices inside the caller's process: one could write files, crash it, or never return, and nothing could stop it. | Splices run in GHC's external interpreter (`ghc-iserv`), a process of its own, in every pass (decision 24). A time limit, `withinSeconds`, stops a call and its interpreter, also for a splice that loops without allocating. `-pgmi` names a wrapper to restrict the interpreter. Checked on real GHC; tests `SpliceGhcSpec`, `GhcEnvironmentSpec`. The splice still runs as the same user. |
| I-05 | The musl recipe was measured only on a test program. | `musl-build.yml` built both demos on Alpine: 153.9 MB and 176.3 MB, no libgmp needed, splices and Core work (decision 23). Run again after decision 24 with the same result (153.9 MB and 176.3 MB). |
| I-01 | Two sessions loading compiled code at once (`splicesFor` twice, found with six concurrent calls) stopped the whole process with the runtime linker's "duplicate definition" error, which cannot be caught. | A process-wide lock first fixed it, and was replaced by the external interpreter of I-02: two sessions no longer share a linker, so none waits for another. Thirty concurrent mixed sessions finish. Test in `SpliceGhcSpec`. Decision 24. |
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
