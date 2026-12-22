# Open issues

What stands between this repository and the standard it sets for itself, found by
reading the code and by running it. Each item gives the evidence, why it matters,
the fix proposed and how to tell it is done. Severity is about what a tool built
on the library would suffer, not about how hard the fix is.

"Fixed in this change" items are listed at the end so the reasoning stays on
record.

No item is open. Each one found has been fixed or decided; they are listed below with what was done.

## Fixed in this change

| Item | What was wrong | Fix |
|---|---|---|
| I-04 | CI measured coverage and set no threshold, and the summary step could not read the test suite's coverage data. | The summary reads every component's data. The library's own modules had 90.66% of expressions used (8818 of 9726) in the first run that gave numbers. `docs/coverage-floor.txt` holds the floor, 90, and the coverage job fails below it, so a drop shows. Raise the floor when coverage rises; never lower it to make a run pass. The weakest library modules then were `Limit` (43%: only the `Deep` handle is limited in the tests), `Config`, `Ghc.Trace` and `Ghc.Messages`. |
| I-03 | Every one of 45 modules was public, so an internal refactor was a breaking change for anyone who had imported one. | The 13 GHC-facing modules (`HInsight.Ghc.*` except `Session`) are `other-modules`. No other package, test, example or benchmark imports them (checked by reading every import). The 32 exposed modules are the facade, the result types the sibling packages build on, and the refactoring gate. They are listed in `docs/api-modules.txt`, and CI (`scripts/check-api.sh`) fails when the list in `hinsight.cabal` differs from it or a module under `src` is named in neither list. A split into a private and a public library was not used: it would leave the re-exported types without Haddock documentation. Decision 25. |
| I-06 | A GHC error with no source position was attributed to the file being changed, so it refuses the change. | Kept on purpose: `VerifiedPlan` means GHC accepted the result, and a message with no place cannot be shown to be about another file. Refusing is the direction that cannot do harm. Stated in decision 21 and tested (`ChangeTypeSpec`). Narrow the rule only on a real case, from GHC's own text for it. |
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
