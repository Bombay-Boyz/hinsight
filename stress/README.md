# hinsight-stress

A large project that runs hinsight over extreme inputs. It is a package of this
repository (`hinsight-stress`), built with everything else, and it is not part of
hinsight's API.

It has four parts:

- **Outliers.** `corpus/outliers/` holds 29 hand-written files and 5 small
  projects that sit at the edges of what GHC accepts: an empty file, a file of
  comments, tabs, wide Unicode, a CPP file, GADTs, type-level arithmetic,
  rank-N types, overlapping instances, ambiguous types, a reduction-depth
  overflow, scope errors, a parse error, many errors in one file, typed holes,
  a bank built on `STM`, `MVar` and `forkIO`, and Template Haskell splices that
  succeed, fail, run `IO`, loop and hang. The projects hold an import cycle, a
  module that does not compile, an import of a module that is not there, a
  missed specialisation and splices that use another module.
  `hinsight-stress outliers` writes 13 more, generated: CRLF and BOM files, a
  line of 100,000 characters, 150 type mismatches and 40 typed holes in one
  file, a module of 5,000 functions, a record of 250 fields, a sum of 400
  constructors, 200 nested brackets, a pipeline of 100 stages, 50 imports, a
  200,000-character literal and a function that forks 200 threads.
- **Fleets.** `hinsight-stress generate` writes a project of any size: `P`
  packages of `L` layers of `W` modules. A module of one layer imports two of
  the layer below, so the import graph is a deep, wide DAG. Faults (a type
  mismatch, a typed hole) are only in the top layer, which nothing imports, so
  the outcome of every file is known. Some modules fork threads. Package `k`
  also has a `Bridge` module that imports package `k-1`. One package is a single
  project; several are a multi project.
- **Concurrency.** `run` analyses every file at once, `--jobs` at a time, in one
  process, under `-threaded -N`. `--repeat K` runs each case `K` times in the
  same pool and reports any case whose counts differ between runs.
  `--all-modes` runs a file in all four modes (analyse, chains, splices, core)
  at the same time. Each call has its own time limit (`--limit`, or `limit=N` in
  a manifest line), so the splices that loop or hang end as `failed:timeout`.
  In a cabal environment, calls for one project are serialised by hinsight-cabal's
  lock and calls for different projects run in parallel.
- **Tadka.** `--render graphical|narratable|json` draws what hinsight found with
  [Tadka](https://hackage.haskell.org/package/tadka) after all the work is done,
  one file after another, through `hinsight-tadka`. A finding that cannot be
  drawn is reported, and the exit code is 1.

## Run it

You need GHC 9.10.3 and cabal. From the repository root:

```sh
# one command: build, generate everything, run everything at once
stress/run.sh

# bigger, harder, and drawn with Tadka
PACKAGES=8 LAYERS=10 WIDTH=12 JOBS=8 REPEAT=3 RENDER=narratable stress/run.sh
```

Or step by step:

```sh
cabal build hinsight-stress:exe:hinsight-stress
stress=$(cabal list-bin hinsight-stress:exe:hinsight-stress)

# a single project: one package
$stress generate --out /tmp/gen/single --packages 1 --layers 8 --width 8
$stress run --project /tmp/gen/single/pkg0 --jobs 4

# a multi project: four packages, and the project that holds them
$stress generate --out /tmp/gen/multi --packages 4 --layers 6 --width 6
$stress run --project /tmp/gen/multi --jobs 4

# the outliers, every one in every mode, three times over
$stress outliers --out /tmp/gen/outliers
$stress run --project stress/corpus/outliers --project /tmp/gen/outliers \
  --all-modes --repeat 3 --jobs 4 --limit 120

# several projects at once: one pool, so files of different projects run together
$stress run --project /tmp/gen/single/pkg0 --project /tmp/gen/multi \
  --project stress/corpus/outliers --jobs 8

# draw the findings with Tadka (graphical, narratable or json)
$stress run --project stress/corpus/outliers --render graphical --jobs 4 > /tmp/tadka.txt

# in the environment cabal reports for each file (needs the project's own
# cabal.project, which `generate` writes), where Bridge modules resolve
$stress run --env cabal --project /tmp/gen/multi --jobs 2 --limit 300
```

`run` prints one line per case to standard error: mode, file, time, and the
counts hinsight reported (every count is counted by hinsight, nothing is
inferred). The diagnostics Tadka draws go to standard output.

The exit code is 0 when every case agrees with its `expectations.txt`, no case is
unstable and every finding could be drawn; otherwise it is 1.

`hinsight-stress run +RTS -N4` sets the number of capabilities; the default is
`-N`, every core.

## Expectations

`expectations.txt` in a project folder holds one line per case:

```
Gadt.hs | analyse | status=ok mismatches=1 holes=0
SpliceHang.hs | splices | limit=8 status=failed:timeout
pkg1/src/Gen/P1/Bridge.hs | analyse | env=cabal status=ok mismatches=0
```

Only the keys listed are compared. `status` is `ok` or `failed:<tag>`, where the
tag is `timeout`, `dependency-failed`, `ghc-threw`, `source-not-found`,
`target-not-in-graph`, `core-failed`, `libdir-not-found`, `crashed` (an
exception escaped hinsight) or the stage of any other `InsightError`. `env=cabal`
restricts a line to runs with `--env cabal`; `limit=N` is the time limit of that
case in seconds. Files without a line run once, in analyse mode, with nothing
expected. `corpus/outliers/expectations.txt` was written from what hinsight
reported on GHC 9.10.3; when a change of hinsight changes a count, the run says
which, and the line is changed on purpose.

## Tests

`cabal test hinsight-stress-test` checks the harness: the generators are
deterministic and put faults only where they say, the manifest reader, the
discovery of cases, and the pool (results in order, no more than `--jobs` at
once, errors rethrown). It does not run GHC.
