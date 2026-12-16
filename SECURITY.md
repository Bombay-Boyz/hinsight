# Security

## What running hinsight means

hinsight asks GHC to typecheck, and for some questions to compile, the file you
give it and the project modules it imports. **Template Haskell splices run while
GHC does this**, so analysing a file can run any code that the file or its
imports contain: write files, start processes, read the environment. Typechecking
is not a safe way to look at code you do not trust.

This was checked: analysing a file whose splice writes a file did write it.

What follows from that:

- Analyse only code you would be willing to build. For anything else, run
  hinsight in a container or a user account that has nothing to lose.
- A call can be given a time limit with `withinSeconds` (`HInsight.Limit`). A
  splice that waits or computes in Haskell is stopped at the limit and the call
  gives `TimedOut`; this was checked with a splice that never returns, and the
  next analysis in the same process worked. It does not stop code stuck in a
  foreign call, and GHC may be left part-way through loading. Without
  `withinSeconds` a splice that never returns never returns. For a guarantee,
  run the analysis in a process you can stop.
- hinsight never writes to the files it analyses. A refactoring is returned as
  a plan; the caller decides whether to write it.

## Reporting a vulnerability

Please report privately, through the repository's Security tab
("Report a vulnerability"). If that is not offered, open an issue that asks for a
private way to send details, and put no details in it. Include the GHC version,
the hinsight commit and the smallest file that shows the problem.

There is no embargo process beyond that: reports are read by the maintainer, and
a fix is announced in `CHANGELOG.md` once it is released.
