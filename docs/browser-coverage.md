# Coverage from browser sessions

Unit-test coverage (`make coverage`) can't see what a person actually exercises
in the editor: views, update cycles, the worker round trip. This workflow
builds Hazel with bisect_ppx instrumentation, lets you use it in a browser, and
turns the session into the same kind of report.

## Usage

### 1. Build and serve an instrumented Hazel

```sh
make coverage-web     # if fmt reformats a file, this fails once; run it again
make serve            # http://localhost:8000
```

It's a dev build with bisect_ppx instrumentation. It looks like ordinary Hazel,
except for an extra download button at the bottom of the sidebar's icon rail.
`make dev` (or any build without `make coverage-web`) puts back an ordinary
build.

### 2. Use Hazel

Do whatever you want covered. Reload the page first if you want the session to
start from zero: the counters cover everything since the page loaded.

### 3. Download the coverage

Click the download button on the sidebar rail, or run
`hazelCoverage.download()` in the browser console. Chrome saves
`hazel-<timestamp>-main.coverage` plus one `hazel-<timestamp>-worker<n>.coverage`
per evaluation worker. It may ask once whether the page can download multiple
files.

### 4. Put the files in a folder of their own

The report reads every `.coverage` file under the folder you give it, so
don't point it at `~/Downloads` itself.

```sh
mkdir -p ~/hazel-coverage/session1
mv ~/Downloads/hazel-*.coverage ~/hazel-coverage/session1/
```

If you downloaded more than once during one page load, keep only the newest
set: each download already includes everything before it.

### 5. Generate and open the report

From the repo root, on the same checkout the build was made from (the files
record source positions):

```sh
make coverage-web-report COVERAGE_DIR=~/hazel-coverage/session1
open _coverage-web/index.html
```

The command prints an overall `Coverage: hit/total (percent)` and writes an
HTML report to `_coverage-web/`. The index lists every file with its percentage.
Clicking a file shows its source, with lines that ran in green and lines that
never ran in red.

### Reading the numbers

- The overall percentage is out of everything instrumented in the bundle,
  including modes and features the session never opened. The per-file numbers
  for the area you were testing are the useful part.
- To combine sessions, point `COVERAGE_DIR` at a parent folder
  (`~/hazel-coverage`): the report sums every file beneath it.

### Reviewing a PR with it

For a PR that changes behavior, the question is whether anyone actually ran
the code it changed. Codecov's patch coverage on the PR answers that for the
unit tests; a browser session answers it for the editor itself.

1. Check out the PR (`gh pr checkout <n>`), then `make coverage-web` and
   `make serve`.
2. Reload the page, then exercise what the PR changes, starting from its test
   plan. Keep the session focused: everything you do counts.
3. Download the coverage into a fresh folder, as above.
4. List the changed lines your session never ran:

   ```sh
   make coverage-web-diff COVERAGE_DIR=~/hazel-coverage/pr<n>
   ```

   It compares against `origin/dev` (set `BASE=` for a stacked PR), and prints
   each changed file under `src/` with the line ranges that are instrumented but
   never ran, then how many changed lines ran overall. Changed files that
   aren't in the bundle at all are listed separately.
5. For each line it lists: try to reach it in the browser, or check whether a
   unit test covers it (Codecov's patch report). Changed code that neither a
   test nor a person ran is worth asking the author about.

Not every unrun line is a problem: error paths and rarely used settings may be
hard to reach by hand, and those are often better covered by a unit test. Read
the list as "here's what nobody has seen run yet", not as a pass/fail.

### Scripted sessions

For a scripted session (Playwright, Claude in Chrome), `hazelCoverage.files()`
returns the same files as `[{name, contents}]` without downloading anything.
Write each `contents` to `<name>` in a folder and use it as `COVERAGE_DIR`. An
agent reviewing a PR can run the PR's test plan in a browser this way, then
report the `make coverage-web-diff` output alongside its findings.

## How it works

- Every library under `src/`, and the `main` and `worker` executables, declare
  this stanza, so `--instrument-with bisect_ppx` instruments the web bundle too:

  ```dune
  (instrumentation
   (backend bisect_ppx --exclusions scripts/bisect.exclude)
   (deps %{project_root}/scripts/bisect.exclude))
  ```

  A new library or executable under `src/` needs the same one.
- `scripts/bisect.exclude` is generated at build time by
  `scripts/gen_bisect_exclude.ml`. It leaves the serializers that
  `[@@deriving sexp]` and `[@@deriving yojson]` generate out of the numbers,
  here and in `make coverage`. Handwritten functions with those names stay
  instrumented.
- Under js_of_ocaml, bisect writes nothing at exit. The page pulls the
  counters out itself through `CoverageHook` (`src/web/util/`).
  `HAZEL_WEB_COVERAGE=1` selects the variant that calls `Bisect.Runtime`. Every
  other build gets one that does nothing, so ordinary and release bundles never
  link bisect.
- The main thread and the evaluation worker each have their own counters. The
  worker posts its snapshot to the main thread after every result
  (`ServerMessage.Coverage`). `WorkerClient` keeps the latest snapshot of the
  live worker and the last one from each worker it restarted after a timeout.

## Caveats

- **No reset button.** Reloading is the only way to zero the counters: bisect's
  own `reset_counters` misses the last point of every file. Duplicate downloads
  leave percentages unchanged but double the visit counts.
- **Page load counts.** Startup code shows up as covered in every session.
- **Exporting doesn't count itself.** The counters are snapshotted before the
  rest of the export runs, so most of `CoverageExport.re` shows as not run.
- **A timed-out evaluation is lost.** When an evaluation times out, the worker
  is terminated before it can report. Everything up to its last completed
  result is kept.
- **Instrumented builds are slower** and the bundles are much larger. Very slow
  evaluations may reach the evaluation timeout sooner than in a normal build.
- **Absent is not 0%.** As with test coverage, a module that is never linked
  appears in neither the numerator nor the denominator.
