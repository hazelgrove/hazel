# Performance

Two kinds of test watch Hazel's performance in CI. The **performance tests**
count work: the same build gives the same answer on every run, so they can block
a merge without false alarms. Timings do not have that property, so they stay in
the **performance report**, which only advises.

One more check runs with the performance tests, as it is the report's own
comparison: that the evaluator's cache gives no [stale results](#stale-results).

| | Budgets | Scaling check | Performance report |
|---|---|---|---|
| Where | `test/evaluator/Test_PerfBudgets.re` | `bench/scaling/` | `bench/`, `.github/workflows/perf-report.yml` |
| Catches | the evaluator doing more work on a small fixed program, or a key building terms | a stage's work growing too fast with the size of the program | changes against the merge base in work and time, over more programs |
| Measures | steps taken, term nodes built, statics runs | how often each block of code ran | counts and wall time |
| Blocks a merge | yes | yes | no |
| Takes, once built | about 4 s | about 10 s | several minutes, mostly its two builds |
| Run it | `make test-perf` | `make test-perf`, or alone with `dune build @scaling` | `bench/perf-compare.sh origin/dev` |
| To accept a deliberate change | raise the budget | add the stage to `known` in `scaling.re`, or raise its exponent there | nothing to do; explain it in the pull request |
| Details | [test README](../test/README.md#performance-budgets) | [Scaling benchmarks](#scaling-benchmarks) | [below](#the-performance-report) |

`make test-perf` (`dune build @test-perf`) runs the performance tests and nothing
else, and `make test-quick` and `make test` leave them out. In CI they are the
step **Performance tests** of the required `Fast checks`, which runs even when
the quick tests failed. `make ci-quick` runs all of `Fast checks`' tests, and
`make ci` the full suite and the performance tests.

Both are ratchets, so they also fail when something improves by enough: lower
the budget, or the entry in `known`, to record it. Give the reason for a raised
budget or a new entry in the commit (and, in `known`, in a comment).

A new test belongs with them if it counts work and gives the same answer on
every run: attach it to the `test-perf` alias. A timing never does.

This page is the one full description of the report. The files that make it
up say what each is and point here; the thresholds are constants in the code,
named below rather than quoted, so that this page cannot drift from them. Most
live at the top of `bench/perf_report.py`, and the report itself prints the
values it used.

## Stale results

Evaluating a program again after an edit, with the cache of the run before it,
must give what an evaluation from scratch gives: the same final result, and the
same result of every test. `perf_incr.bc.js --compare hazel-programs` checks
that for every program there and for two generated edits, once each and without
timing or counting, and fails if one differs. It runs with `make test-perf`, so
in the required `Fast checks`, and only on the pull request's own state: a fault
that its base has does not stop a pull request that repairs it.

It is the comparison that the performance report makes before it times a
program ([below](#the-performance-report)), in the same function. A program that
ends unfinished (`indet`) or with a failing test (`failed-test`) is compared,
with what is inside its holes, and passes. One that does not parse, crashes or
goes over the step limit fails, as nothing was compared. If only the run with the
cache crashes or does not end, that is a wrong result like any other.

A failure names the program, the edit and what differs, for example ``test 3 in
the text, `test a == b end`: run 1 is Fail from scratch, Pass with the cache``. The cache then replayed an entry
that the edit should have invalidated: look at what `EvalInfo` records for the
expressions around the edited literal, and at `IncrEval`. To run it alone:

```sh
dune build ./bench/perf_incr.bc.js
node --stack-size=8192 _build/default/bench/perf_incr.bc.js --compare FILE_OR_DIR...
```

`bench/sameResults.re` decides whether two results are the same, also for the
incremental laws in `test/evaluator/`. Those take generated programs, and in the
full tests up to three other edits of each program in `hazel-programs`
(`Evaluator.IncrCorpus`), so a fault that only another edit shows is found there.

`make test-perf` also checks the check: with `--stale`, the run with the cache
gives what the programs in `bench/stale/` gave before the edit, and the output
must be `bench/stale.expected`. If you change a message, run
`dune promote bench/stale.expected`.

## The performance report

`.github/workflows/perf-report.yml` runs on every ready-for-review pull request
into `dev` (drafts are skipped until marked ready), and again when a stacked
pull request is retargeted to `dev`. It compares the PR head against its merge
base with `dev` and shows up as the **Performance report** check. It is not a
required check and should not be made one: wall time on a shared runner is too
noisy to gate on. No result of a measurement turns it red. It goes red when the
head gives a [wrong result](#stale-results) with the evaluator's cache, when it
did not do its work (below), or when the tooling breaks.

It can also be started by hand for one pull request (**Run workflow** on the
Actions page, or `gh workflow run perf-report.yml -f pr=NUMBER`): it measures
that pull request's head against its merge base and comments as the ordinary
run does. It refuses pull requests from forks, because a run started by hand
may write `dev`'s caches.

Click into the check (its job summary) for the tables. A **PR comment** appears
only when something changed significantly, or nothing was measured (below). It
is one comment, edited on later pushes: updated while the change persists, and
marked resolved, with the old report collapsed, once a push that compared
everything no longer shows it. If a later push makes a change significant again,
the resolved comment is replaced by a new one, so that it notifies. Converting the PR back to a draft marks a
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

The job **fails** if a harness does not build on the head; if it builds for
the base neither as the head has it nor as the base has it; or if nothing was
compared. It also fails for a wrong result on the head, which the report keeps
even if the harness stopped in a later round. For a harness, the message names
which and ends with the end of the build log. One
exception: a base from before a harness existed, which has no file of its own
to build, is not a failure. When the job fails this way, or nothing was
compared at all, the report starts with **Nothing was measured** (for the
comparisons concerned), and that is commented like a significant change. An
earlier comment's findings are not replaced by it, though: they stay, under a
note that nothing was measured, and why. (A failed run that did find a
significant change in the rest replaces them with its report.) A failed job
never marks a comment resolved.

An incomplete report posts no comment of its own. So once the check has
finished green, no comment means nothing significant was found in what was
compared; the job summary says whether that was everything. A red check with no
comment means the tooling broke before there was a report. Forks get the check
but not the comment.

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
count the budgets use) on a cold run of every program in `hazel-programs/` (but
the large ones in `mega/`) and of `bench/eval-bench.hz`, after statics and elaboration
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
the same programs of `hazel-programs/` (tutorial lessons, `.hzt`, as their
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

- The from-scratch run starts with an empty cache.
- The incremental run starts with the original program's cache.

The benchmark exercises both paths regardless of the worker's size threshold
(`WorkerServer.wants_incremental`).

After both timers stop, the harness compares the final expressions and the
results of every test instance (`bench/sameResults.re`: as `Equality.semantic`
does, but a `nan` on both sides at the same place is equal, and two holes only
if what is in them is). A final result
counts as finished when it is a value in substitution mode, the form the
evaluator returns it in.
Disagreement produces a `mismatch` status naming the differing result. On
the head that is a wrong result, not a measurement: the report opens the
section with it, and it fails a required check ([Stale results](#stale-results)).
Indeterminate results (including dynamic error holes) or unfinished tests
produce `indet`. A program with a test that fails as written produces
`failed-test`. A test that fails only after the edit (the last literal is
often what a test expects) does not, as long as both runs agree. These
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
ratio and the ratio of summed times. It lists changes in counts. The job
summary adds the full table and the programs that crossed into or out of
being slower.

*Significant:* a program's incremental step count moves by the work
counts' rule; the head gives a wrong result with the cache, also if the base
does; a program measured on the base is not on the head; the head's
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
`bench/sameResults.re`, `bench/sameResults.rei`, `bench/perf_work.re`, `bench/perf_incr.re` and `bench/hazel_bench.re` into the base checkout and builds each executable there
and in the head; both sides run on the head's programs.

So the base may be given a program it cannot read, for instance one in syntax
that the PR adds. It then evaluates whatever it recovers, which may stop early
or go wrong. Both harnesses record each program's number of static errors, and
where the base has more than the head, its result is shown as `static-errors`
and not compared.

If the head's harness does not compile against the base, typically because
the PR changes an API the harness calls and updates the harness to match, the
base is built with its own harness instead, and the report says so (the two
harnesses may then differ in what they measure, and an older base harness
without `static_errors` leaves the guard above off). If that does not build
either, or the base has no harness (it predates this report, or `bench/`), that
measurement is reported as not compared, and the rest of the report still runs.
Only the first of these two turns the check red.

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

The comparison and rendering (`bench/perf_report.py`), the sticky comment
(`bench/perf_comment.js`, run by the workflow's comment jobs) and the builds in
`bench/perf-compare.sh` (`bench/test_perf_compare.py`, which compiles nothing)
have tests, standard library only, which the workflow runs before measuring:

```sh
python3 -m unittest discover -s bench -p 'test_*.py'
node --test bench/test_perf_comment.js
```

After building `bench/perf_incr.bc.js` and `bench/perf_work.bc.js`, the same
Python command also runs the harness smoke tests in `bench/test_perf_incr.py`,
including the editor counts (each skipped without its bundle). CI runs them after building the head's bundle, with
`PERF_INCR_BUNDLE` pointing at it, which makes a missing bundle a failure
rather than a skip. An editor profiler that crashes or runs longer than
`EDITOR_TIMEOUT_S` in these CI tests is a warning, not a failure: the report
says what it did not compare.

### Running it locally

Compare your checkout against `dev` the way CI does (a few minutes, mostly the
two builds):

```sh
bench/perf-compare.sh origin/dev
```

It runs `dune` directly if your opam switch is loaded, and through `opam exec`
otherwise. It checks the base out as a worktree under `_perf/base` (git-ignored, and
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
  program's `IncrEval.reused` before and after.
- **Something got faster:** good. If it is a budget program, lower the budget
  (`Test_PerfBudgets` will insist).

## Test times

What the quick tests themselves cost, so that a pull request that makes them
much slower is seen before it lands. `Fast checks` measures it in its ordinary
run (nothing runs twice) with `bench/test_times.py`: the processor time of
building the test program and of running it, from dune's own trace of the build
(`_build/trace.csexp`), and that of each test, which `haz3ltest` writes beside its
report. The numbers are kept with the run as `test-times-<machine>-<commit>`. Where dune
had the tests' result (test/README.md), they did not run and have no times:
`measure` says so, and there is nothing to limit or compare but the build.

GitHub's machines differ in speed by up to 80%, so seconds alone say little. The
**instructions** the test processes execute, which `perf` counts, varied by at
most `SPREAD_PCT` percent over ten runs of one commit. So the time of a run is
given as what it would have been on the machine it is compared with. For the
build, the modules whose compiled output is the same on both sides tell how fast
each machine was; they count as unchanged. A module that came from dune's cache
counts with the time of the run that compiled it.

**Two limits block a merge** (the step **Test time limits** of `Fast checks`): one
quick test over `TEST_LIMIT_S` seconds, or one module over `MODULE_LIMIT_S` seconds
to compile, both at the speed of the faster of GitHub's machines. The message
names it. For a test, mark it `` `Slow `` (the nightly run has it) or lower its
count; for a module, split a large list of tests into several values. If it has
to stay as it is, add it to `KNOWN_TESTS` or `KNOWN_MODULES` in
`bench/test_times.py` with its seconds and the reason. An entry that nothing needs
any more gives a warning: remove it.

**The total never blocks.** The check **Test times** compares with the numbers
stored for the merge base on `dev`, or for the nearest `dev` commit before it that
has some from the same kind of machine. It is green, or grey when a total differs
by more than `TOLD_PCT` percent and more than twice the spread. It says how much
of that is tests the branch adds or drops, and names old ones that got slower
(one or so may be there by chance), and the quick tests that are new or slower and
take clearly more than one should (over 1.5 times `SLOW_TEST_S`). The summary of the job **Compare test times**
has the tables, for forks too, which get no check of their own.

## Scaling benchmarks

Part of the performance tests, and so a merge gate. A budget catches a slower
constant on one program. The scaling check catches a wrong growth rate, such as
nested `let`s taking 4^depth passes (#2603), which a small program can hide. It
is the first slice of
[#2771](https://github.com/hazelgrove/hazel/issues/2771).

`bench/scaling/families.re` holds the program **families**, each a generator of
programs of size `n`. For each, `bench/scaling/scaling.re` doubles `n` up to the
family's largest size and counts the work of eight stages: `parse` (text to
zipper), `make term`, `statics` (with elaboration), `syntax` (`CachedSyntax`),
`eval` (cold), `edit`, a digit typed into the middle of a program that is
already open, through `Editor.Update` with the previous state, `re-eval`, the
evaluation after that edit with the cache of the first, and `unfinished`, a `(`
typed there and the term made after it, which completes the item it is in. A
family whose programs the fast parser cannot read may count only statics
(`statics_only`), and one that grows a value rather than its text only `eval`
(`eval_only`). `let chain` and `list` also count single passes that the page
makes and these stages leave out, such as selecting all and formatting a result.

The `probe display` family starts with values. It varies the number of
samples at width 20 and the width of lists of numbers, strings and records.
It also varies list length at width 20. That last check expects constant
work on redraw, after the first display has counted the linked list for its
exact omission marker.

**Work** is a count, not a time: V8's block coverage of the bundle, which is how
often each function, loop body and branch ran (`bench/scaling/count_work.js`).
It sees what the evaluator's step count cannot, such as a step that merges a
whole map. To make the counts exact, V8's optimizing compilers are off, the
random seed is pinned, and `bench/scaling/run.js` gives each family a process of
its own, so that memo tables do not carry over. The numbers can still differ a
little between versions of Node and between builds with different flags; the
growth rates hardly do.

**The growth rate** is the `k` for which `a + b * n^k` passes through the last
three sizes. Including the fixed cost `a` lets small programs show their growth.
A stage fails when `k` is more than `tolerance` above the expected exponent.
The editor stages expect linear growth except for the fixed-width redraw above. Editing still visits the chain and
assembles the infos and syntax for the program.

For edits of a literal, V8 counts calls to both halves of a binding,
`let_binding` and `let_finish`. The let chains and the type chain require one
of each per edit. Module members and the typed and loaded modules require
two, for the member and its enclosing binding. Loading must use the fast
parser without falling back to typing. At each size the two type chains must
check all `n` type declarations on first load and none after the edit.
The chain of modules still assembles the modules themselves.

In `live names`, changing `let y0 = x0` to `let y0 = x01` makes just `x0`
newly unused. Only `y0` needs its definition checked. Its own pattern and
the `n` preceding patterns need finishing because each pattern records the
uses in its scope. The family measures the cold check and the edit, leaving
out evaluation because the evaluator separately projects its reuse map
onto all the live names.

A stage that is far past its limit stops its family early, so that an
exponential bug fails in seconds rather than hanging.

Run it with `dune build @scaling`. To see every count for some families, build
the bundle and name them:

```sh
dune build ./bench/scaling/scaling.bc.js
node bench/scaling/run.js _build/default/bench/scaling/scaling.bc.js \
  "let chain" "nested lets"
```

For a digit inside **one large definition**, use the same bundle and
counter directly. Choose `module`, `list`, `table`, `case`, `chain`,
`member-chain` or `chain-case` and a positive size (members, elements,
rows, rules or local bindings). Compare `chain` with `member-chain` to
edit the same function alone and inside a module. For collections in
local bindings use `local-table`, `local-list` or `local-case`.
`member-local-table` puts the table inside a second function in a
member. In `inline-local-table` the member shares both brace lines.

```sh
node --stack-size=8192 -r ./bench/scaling/count_work.js \
  _build/default/bench/scaling/scaling.bc.js --definition table 500
```

This prints edits at the first, middle and last number. Each starts from
the original text with fresh IDs and its own warm measurement cache.
The four work counts are the action, the editor calculation
with the old statics, the semantic read and the fresh statics. This separates
the path to the next draw from work the browser can defer. It excludes the
draw itself. The last columns count chunks measured anew, items parsed
and total chunks. These diagnostic sizes do not run in CI.

CI edits a number in the middle of each 64-line shape. A single rebuilt
chunk can be the entire definition, so the budgets count lines measured
again. For a list of numbers the parser keeps the grouping. For a table
or a case it also keeps the terms of unchanged rows or patterns.

A function with local definitions can keep the very same terms and still
copy every binding back into the program maps. The chain budget therefore
also counts the term bindings contributed by changed items. Each enclosing
`let` needs its new body. Only the edited definition needs a new pattern
or value. A separate budget checks a table in a function with just one
or two local definitions. Counting skeleton builds also catches a second
read of the rows during collection of a member's whitespace.

To time **keydown to the changed token** in Chromium, build each version
with `dune build --profile release src` and serve each `_build/default/src/web/www`
on localhost. Use a machine with Chromium and Node's `playwright-core`
available. Set `CHROMIUM` if the executable is outside `/usr/bin`.
Use the scaling bundle from the new checkout for both sites.

```sh
dune build --profile release bench/scaling/scaling.bc.js
ulimit -s 32768
node bench/scaling/typing.js _build/default/bench/scaling/scaling.bc.js \
  "$BASE_URL" "$HEAD_URL" 2000 table list case chain member-chain local-table
```

This alternates five times, with one fresh headless browser per turn.
It pastes the generated program into Scratch, waits for the result,
clicks after the middle number and types ten ones. One JSON line per
turn gives the starting one-minute load average, the chunk count and
ten pairs of times in milliseconds. Both start at keydown. `total` ends
at the mutation containing the edited token and `next` at the following
animation frame callback. Neither measures physical display latency.
Keep the first keys when computing the median and report the range of
the five turn medians. Compare the first key with keys six through ten
to see whether warming up matters.

The scaling harness also compares block counts on startup.
Replacing a list must stay within 88% of reading it once, and restoring
unchanged siblings must take at most twice the work of scanning them.
For a digit in a local table, updating the outline must take at most
half the work of building it from scratch. Updating the paths to its
entries must take at most a quarter of indexing them from scratch.
Hiding old decorations and answering a lookup per row must take at
most a third of that full index. A single lookup must take at most
half the work of the batch. Repeating the batch on a second key in the
same definition before the next type check must take at most a quarter
of the first key's work.

### When it fails

The message gives the family, the stage, the work at each size and the factor
for each doubling. Look for something done once per part of the program that
itself walks the whole program: a list lookup by index, a map rebuilt at each
level of nesting, a definition analyzed more than once.

If the growth cannot be avoided for now, add the stage to `known` in
`scaling.re` with the exponent to hold it to and a comment saying why. That is
the lowest whole power that passes, or, for exponential growth, about what it
fits as: rounded up to a whole power, the limit could let a worse base through.
`known` also lists what was already growing too fast when the check was added.
When one of those improves by a whole power, the check fails until its entry is
lowered, or deleted if the stage no longer needs one. That records the
improvement and keeps it.

### Adding a family

1. Add an entry to `Families.all` in `bench/scaling/families.re`: a name; `text`,
   the program of size `n`; `edit_after`, a piece of that text about halfway
   through, after which the edit types a digit; `largest`, a power of two; `probed`,
   whether to evaluate with everything probed; and `by_typing`, whether to
   use `Parser.to_zipper` directly. Set it to true to measure typing even if
   the fast parser accepts the text. False uses the normal slide loader.
   If `bench/` or a test already has a generator for it, use that one.
2. Vary one thing. A program that gets both longer and deeper does not say which
   of the two costs too much.
3. Run the family by name and read its counts. Each doubling should settle
   towards x2. Choose `largest` (64 for most) so that the fit has settled but
   the family takes no more than two or three seconds.
4. If a stage already grows too fast, that is a finding: report it, and add it
   to `known`.
