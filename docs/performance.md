# Performance

Two things watch Hazel's performance in CI:

- **The budgets** in `test/evaluator/Test_PerfBudgets.re`, part of the quick
  suite and so of the required `Fast checks`. They hold the evaluator's work on
  small benchmark programs (the steps it takes and the term nodes it builds) to
  a ratchet. A count is the same on every run, so it can fail a build without
  false alarms. **They are the merge gate.** See
  the [test README](../test/README.md#performance-budgets).
- **The performance report**, below: wider and noisier, and advisory only.

This page is the one full description of the report. The files that make it
up say what each is and point here; the thresholds are constants in the code,
named below rather than quoted, so that this page cannot drift from them. Most
live at the top of `bench/perf_report.py`, and the report itself prints the
values it used.

## The performance report

`.github/workflows/perf-report.yml` runs on every ready-for-review pull request
into `dev` (drafts are skipped until marked ready), and again when a stacked
pull request is retargeted to `dev`. It compares the PR head against its merge
base with `dev` and shows up as the **Performance report** check. It is not a
required check and should not be made one: wall time on a shared runner is too
noisy to gate on. It succeeds whatever it measures, and goes red only if the
tooling itself breaks.

Click into the check (its job summary) for the tables. A **PR comment** appears
only when something changed significantly. It is one comment, edited on later
pushes: updated while the change persists, and marked resolved, with the old
report collapsed, once a push that compared everything no longer shows it. If a
later push makes a change significant again, the resolved comment is replaced
by a new one, so that it notifies. Converting the PR back to a draft marks a
comment that shows a change as out of date until the PR is ready again. A run
for a commit that is no longer the PR's head (a re-run of an old run) leaves
the comment alone.

The report makes four comparisons: editor work, evaluator work, incremental
re-evaluation and timings. One is not made when its harness fails on the base,
cannot be built for one of the sides, or has nothing on the base to compare
with. The report says so at the top, and why in that comparison's section. If
nothing else is significant, the report is incomplete: a comment that shows a
change keeps its earlier report and gets a note naming what was not compared,
rather than being marked resolved. A head whose harness crashes or hangs where
the base's ran counts as significant instead.

An incomplete report posts no comment of its own. So once the check has
finished green, no comment means nothing significant was found in what was
compared; the job summary says whether that was everything. A red check means
the tooling broke, and then nothing is commented. Forks get the check but not
the comment.

### What it measures

**Editor work** (`bench/perf_work.re`). The four `editor_calls` entries
measure the same primed `let100` and `let500` move and edit passes as the
timing harness. Each starts after the action and counts calls through
`CachedStatics` and `CachedSyntax`. The js_of_ocaml runtime stubs OCaml's GC
counters, so the harness uses Node's local Inspector with V8 precise coverage
and sums function entry counts in the bundle. Timing runs use a separate
process without profiling, and so does the profiling itself, apart from the
evaluator's counts (`perf_work.bc.js --editor-calls --out FILE`,
stopped after `EDITOR_TIMEOUT_S`). Calls measure work such as recursive AST visits.
They cannot detect every allocation or extra work inside a single call.

Changes of at least `EDITOR_CALL_PCT` percent (as shown, to one decimal) in
either direction, or a missing head counter, trigger the advisory comment even if timing ranges
overlap. Small variations in runtime bookkeeping are ignored. Compare
like builds on the same Node version, since compiler inlining can change
call counts. Editor work is not compared when the harness the base was measured
with has no call counters, or when the evaluator's counts below did not finish
on both sides. A profiling failure leaves the other measurements as they are.

**Evaluator work** (deterministic, `bench/perf_work.re`). The steps the
evaluator's trampoline takes (`Evaluator.evaluate_counting_work_limited`, the
count the budgets use) on a cold run of every program in `hazel-programs/` and
of `bench/eval-bench.hz`, after statics and elaboration
(`StandaloneProgram.prepare`, as the CLI and the budgets set programs up).
Programs that do not finish within `default_step_limit` steps (in
`perf_work.re`) are recorded as over the limit rather than counted. Since a
count does not vary from run to run, any difference is a real one.

*Significant:* a program's count moves by at least `WORK_PCT` percent and at
least `WORK_MIN_STEPS` steps; or a program that finished on the base no longer
does (over the limit, or an exception); or the head's work counter as a whole
crashes or runs longer than `RUN_TIMEOUT_S` where the base's finished. Its last
line of output, in the report, names the program it was on. If the base's work
counter fails, the head's is not run, as there is nothing to compare it with.

**Incremental re-evaluation** (`bench/perf_incr.re`). Whether evaluating
with the incremental cache after an edit beats evaluating from scratch, on
every program in `hazel-programs/` (tutorial lessons, `.hzt`, as their
`@solution`, or their `@code` if they have none) and `bench/eval-bench.hz`.
The harness edits the last numeric or string expression literal in source
order (including the syntax inside projectors), keeping every id as a text
edit would. It adds one to a number or appends `!` to a string; a float
that adding one leaves unchanged (`nan`, an infinity, or one too large for
one to register) is passed over for the literal before it. Programs without
such a literal are skipped as `no-literal`, and programs that are already a
value (no steps from scratch, such as a lesson that is a bare `0`) as
`zero-steps`: there is nothing to re-evaluate, and the overheads of two
empty runs would skew the ratios.

Two additional rows use a small program with two independent chains of
24 additions. `generated/early-literal` changes the first seed from 2 to 3
with its id intact. `generated/structural` wraps that seed in a fresh
addition, `2 + 1`, retaining the original operand. Both edits should
propagate through one chain while leaving the other reusable. They run
once per suite of programs with the same repetition and validation rules.

Each repetition evaluates the original program to seed the cache. The two
timed runs use independent parses of the edited program, so memoized
statics and object comparisons cannot carry over between them. The
incremental run shares ids with the original. Both runs finish parsing,
statics and elaboration before timing starts. Both use
`Evaluator.start_yielding_evaluation` and `Evaluator.run_yielding_slice`
with the same streaming bookkeeping as the eval worker.

- The from-scratch run starts with an empty cache and reuse plan.
- The incremental run starts with the original program's cache. Its time
  includes `ReusePass.reuse_pass`, which the harness also times separately.
  The evaluator receives that plan through `~reuse_stream`, as in
  `WorkerServer`. The benchmark exercises both paths regardless of the
  worker's size threshold (`WorkerServer.wants_incremental`).

After both timers stop, the harness compares the final expressions with
`Equality.semantic.exp` (counting a `nan` on both sides at the same place
as equal) and checks the results of every test instance. A final result
counts as finished when it is a value in substitution mode, the form the
evaluator returns it in.
Disagreement produces a `mismatch` status naming the differing result.
Indeterminate results (including dynamic error holes) or unfinished tests
produce `indet`. Matching failed assertions produce `failed-test`. These
programs are excluded from the timing comparison. Separate untimed
evaluations count trampoline steps on the prepared inputs.

The report alternates `INCR_ROUNDS` rounds per side. Each round runs each
program up to `INCR_REPS` times, stopping after at least one repetition
once `INCR_BUDGET_MS` of wall time has elapsed, including setup and checks.
The report keeps per-round statuses and pools only successful runs with
the same edit and identical work and reuse counts on that side.

The headline is the median of the per-round median ratios of incremental
to from-scratch time, with the range across rounds. Every round on both
sides uses the same programs, requiring a successful measurement and a
positive median from-scratch time in every round. Over the programs
measured on both sides the report also shows how often incremental
evaluation is slower (by more than `TIME_PCT` percent), the median step
ratio, the median share of time in the pre-pass and the ratio of summed
times. It lists changes in counts. The job summary adds the full table
and the programs that crossed into or out of being slower.

*Significant:* a program's incremental step count moves by the work
counts' rule; a program measured on the base is not on the head; the head's
harness crashes or hangs where the base's ran; or, with at least
`TIME_MIN_ROUNDS` rounds a side (not the default), the median time ratio
moves by more than `TIME_PCT` percent with the two sides' ranges of round
medians apart. A change in reused nodes is shown, not flagged: it shows up
in the steps when it matters.

**Timings** (noisy, `bench/hazel_bench.re`). Wall time of:

- the editor's derived-data pipeline, a whole `CachedStatics` pass followed by
  a whole `CachedSyntax` pass, on generated chains of 100 and 500 `let`s, in
  three scenarios: `cold` (a copy with fresh ids, which no memo table has seen,
  as when a program is loaded), `move` (after one cursor move on a primed
  program) and `edit` (after editing one literal of a primed program). In
  `move` and `edit` most of the pass is memo hits, so they also show a
  regression in the memo tables. (An earlier `warm` scenario, a pass over an
  unchanged primed program, showed nothing `move` does not, and was dropped.)
- `rich/cold` checks a module, a polymorphic identity and a sum type with
  exhaustive case analysis, exercising pattern coverage. `rich/tydi` times
  completion of a partial module member after statics.
- `paste/list64`, `paste/list256` and their tuple counterparts measure the
  editor paste action and subsequent MakeTerm pass separately. Compare
  growth across the two sizes when investigating quadratic behavior.
- evaluating `bench/eval-bench.hz` the way `hazel bench-eval` times it: plain
  and incremental (seeding the incremental cache).

Each let-chain scenario is a whole pass, not what the editor does per action: the
editor updates through `Editor.Update.calculate` with the previous state, and
these do not go through it. So `move` and `edit` show what a whole pass costs
after an action, not what the action costs. Timing the editor's real update
path is part of the follow-up plan in
[#2771](https://github.com/hazelgrove/hazel/issues/2771).

The PR defaults retain five timing rounds per side with one measured run
after warmup, and one incremental round with one repetition over the full
corpus. The report lets V8 schedule collections during incremental runs
to avoid hundreds of forced collections. Treat individual incremental
times as diagnostic and use the step counts for regression detection.
Standalone runs can still force collections with `--expose-gc`.

Each round runs every benchmark `--reps` times after an untimed run and keeps
the median. The report runs `--rounds` rounds per side (both default to
`perf_report.py`'s argument defaults), alternating base and head (base, head,
head, base, ...) on the same runner, so drift lands on both. A benchmark that
raises (say, `bench/eval-bench.hz` does not parse on one side) is left out of
that side's round with the exception noted; the others still run.

*Significant:* the median of a benchmark's round medians changes by more than
`TIME_PCT` percent and by at least `TIME_MIN_MS` milliseconds, **and** the
base's and head's ranges of round medians (min to max) do not overlap. All
three, because wall time on GitHub's shared runners varies by 10-40% between
runs, the smallest benchmarks take only a few milliseconds, and an advisory
report that cries wolf gets ignored. Min-max rather than the interquartile
range on purpose: one stray round can widen a range and hide a change, but
cannot invent one. With fewer than `TIME_MIN_ROUNDS` rounds a side, disjoint
ranges happen too often by chance (with 2 rounds a side, a third of the time
for two identical builds), so no timing is flagged. A scenario's `total` is
shown but never flagged on its own, as it only sums its `statics` and
`syntax`. Also significant: a benchmark the base ran in every round that the
head had to leave out of any round (the report shows in how many), or the
head's timing harness crashing or running longer than `RUN_TIMEOUT_S` where the
base's finished.

The timings run as js_of_ocaml under node, release profile: what ships. A native
build is not an option, as the core libraries call JavaScript (for instance
`Util.StringUtil`'s regular expressions).

### How the comparison is built

The measurement code is the PR's whenever it can be. `bench/perf-compare.sh`
copies the head's `bench/dune`, `bench/editorWork.re`, `bench/editorWork.rei`,
`bench/perf_work.re`, `bench/perf_incr.re` and `bench/hazel_bench.re` into the base checkout and builds each executable there
and in the head; both sides run on the head's programs.

If the head's harness does not compile against the base, typically because
the PR changes an API the harness calls and updates the harness to match, the
base is built with its own harness instead, and the report says so (the two
harnesses may then differ in what they measure). If that does not build
either, or the base has no harness (it predates this report, or `bench/`), that
measurement is reported as not compared, and the rest of the report still runs.
Not being able to measure the base never turns the check red.

Both sides are built with the head's toolchain and lock file, so **a PR that
bumps a dependency** (OCaml, js_of_ocaml, a library) measures the new version
on both sides, and the report does not show what the bump itself changed.
Compare such a PR by hand: build the bundles on `dev` and on the PR, each with
its own switch, and run the harnesses (below) on each.

Because the harness is compiled by `make ci-check` (`dune build @check
--profile release` covers `bench/`), a change that breaks it fails `Static
checks` and has to fix it in the same PR. The three bundles themselves are not
part of `dune build`'s default target (nor of `make watch-test`), so nothing
but the report, or asking for them by name, links them.

The comparison and rendering (`bench/perf_report.py`) and the sticky comment
(`bench/perf_comment.js`, run by the workflow's comment jobs) have tests,
standard library only, which the workflow runs before measuring:

```sh
python3 -m unittest discover -s bench -p 'test_*.py'
node --test bench/test_perf_comment.js
```

After building `bench/perf_incr.bc.js` and `bench/perf_work.bc.js`, the same
Python command also runs the harness smoke tests in `bench/test_perf_incr.py`,
including the editor counts (each skipped without its bundle). CI runs them after building the head's bundle, with
`PERF_INCR_BUNDLE` pointing at it, which makes a missing bundle a failure
rather than a skip. If the head's harness did not build at all, CI skips
these tests with a warning instead of failing: the report already says the
build failed. Likewise, an editor profiler that crashes or runs longer than
`EDITOR_TIMEOUT_S` in these CI tests is a warning, not a failure, so that it
cannot keep the report's comment from being posted.

### Running it locally

Compare your checkout against `dev` the way CI does (a few minutes, mostly the
two builds):

```sh
bench/perf-compare.sh origin/dev
```

It checks the base out as a worktree under `_perf/base` (git-ignored, and
removed again afterwards), prints the report and leaves it in `_perf/report/`.
A checkout with uncommitted changes is labelled with its commit and `-dirty`.
`--rounds` and `--reps` trade time for precision (below `TIME_MIN_ROUNDS`
rounds, timings are shown but not flagged), and `--incr-rounds` and
`--incr-reps` the same for the incremental measurements; `--out DIR` puts the report
elsewhere; `--timeout SECONDS` is how long one harness run may take before it
counts as hung. An existing checkout can stand in for the ref: its own `bench/`
files are put back as they were afterwards, though its `_build` keeps the
release bundles.

Or run one harness on your checkout alone:

```sh
dune build --profile release ./bench/perf_work.bc.js ./bench/perf_incr.bc.js \
  ./bench/hazel_bench.bc.js
node --stack-size=8192 _build/default/bench/perf_work.bc.js \
  --out work.json hazel-programs bench/eval-bench.hz
node --expose-gc --stack-size=8192 _build/default/bench/perf_incr.bc.js \
  --reps 3 --out incr.json hazel-programs bench/eval-bench.hz
node --expose-gc --stack-size=8192 _build/default/bench/hazel_bench.bc.js \
  --reps 10 --eval-bench bench/eval-bench.hz --out times.json [--filter let500/edit]
```

`perf_work` logs each program's step count to stderr and writes them all as
JSON to `--out FILE` (use it: without it the JSON goes to stdout, which the
slow parser also logs to); `perf_incr` likewise, with each program's samples
in milliseconds (`--budget-ms` caps a program's reps by wall time); `hazel_bench` writes median milliseconds per
benchmark as JSON the same way.

### When the report flags something

- **Editor work went up:** a primed editor pass makes more function calls,
  e.g. a memo table hits less or does more work on each hit. Profile that
  `move` or `edit` pass for the extra calls and allocations.
- **Evaluator work counts went up:** the evaluator does more steps on those
  programs. If it is intended (a semantics change, say), say so in the PR. If the budget
  programs moved too, `Test_PerfBudgets` will already have asked you to raise
  a budget with the reason in the commit.
- **A timing went up:** check it locally with more rounds
  (`bench/perf-compare.sh --rounds 10 origin/dev`) before chasing it, then
  iterate on that one benchmark with `hazel_bench`'s `--filter`.
- **Incremental steps went up:** the cache reuses less after an edit than
  it did. The table shows the reused nodes next to the steps; compare the
  program's reuse plan before and after (`ReusePass.reuse_pass`).
- **Something got faster:** good. If it is a budget program, lower the budget
  (`Test_PerfBudgets` will insist).
