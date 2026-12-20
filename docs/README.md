# Documentation

Start with the [tutorials](tutorial/), then use the rest as reference.

## Tutorials

| | |
|---|---|
| [1. Your first analysis](tutorial/01-first-analysis.md) | run the demo, read a type mismatch, then do it from a program |
| [2. Typed holes](tutorial/02-typed-holes.md) | the ranked fits, and putting one in the hole |
| [3. What GHC logged](tutorial/03-what-ghc-logged.md) | chains, splices and Core |
| [4. Refactoring with a verified plan](tutorial/04-refactoring.md) | extract, move and change type |
| [5. Embedding hinsight](tutorial/05-embedding.md) | handles, testing, project flags, threads and trust |

Each tutorial has a program in `../examples/`, built by CI.

## Reference and record

| | |
|---|---|
| [decisions.md](decisions.md) | every deliberate choice and departure from the standard, with the reason |
| [feasibility.md](feasibility.md) | what GHC exposes and what it does not |
| [prior-art.md](prior-art.md) | what already exists and how this differs |
| [phase-environment.md](phase-environment.md) | the design of project environments |
| [phase-explanation.md](phase-explanation.md) | the design of the explanation passes |
| [bump.md](bump.md) | how to move the GHC pin |
| [hinsight_pending_work.md](hinsight_pending_work.md) | the design record of the refactoring, ranking and Core work |
| [api-modules.txt](api-modules.txt) | the exposed modules, checked by CI; every other module is hidden |
| [coverage-floor.txt](coverage-floor.txt) | the floor of expressions used, in percent, that CI enforces |

The design records (the two phase documents and the pending-work record) name
modules as they were when written; the modules that are public today are the
ones in `api-modules.txt`.

Also at the repository root: [README](../README.md), [issues.md](../issues.md)
(the review's findings and what was done about each), [SECURITY.md](../SECURITY.md),
[CONTRIBUTING.md](../CONTRIBUTING.md), [CHANGELOG.md](../CHANGELOG.md) and
[ENGINEERING_STANDARD.md](../ENGINEERING_STANDARD.md).
