# Performance

**Only counts decide whether performance changed.** The required performance
tests check fixed budgets and growth rates. The advisory report compares a
pull request with its merge base. Times and live heap sizes in the job
summary help explain the numbers. Neither can trigger a finding.

| Check | What it catches | Where to look |
|---|---|---|
| [Budgets](../test/README.md#performance-budgets) | Extra evaluator steps, term nodes or statics runs on fixed inputs | `test/evaluator/Test_PerfBudgets.re` |
| [Scaling](#scaling-benchmarks) | Work growing too quickly with program size | `bench/scaling/` |
| [Stale results](#stale-results) | A cached evaluation that disagrees with a fresh one | `bench/perf_incr.re` |
| [Performance report](#the-performance-report) | More or less work on individual programs and stages | `bench/perf_report.py` |

`make test-perf` runs the first three checks. They run as a separate step of
`Fast checks`, even when quick tests fail. Both `make ci-quick` and `make ci`
include them. Neither `make test-quick` nor `make test` does.

Budgets and scaling limits also fail when an improvement makes a limit
obsolete. Lower it to keep the gain. Explain any increase in the commit and,
for scaling, in the entry in `known`.

## Stale results

After an edit, evaluation with the previous cache must give the same final
expression and the same result for every test as evaluation from scratch.
`make test-perf` checks this on the head alone. To run just that check, use

```sh
dune build ./bench/perf_incr.bc.js
node --stack-size=8192 _build/default/bench/perf_incr.bc.js --compare hazel-programs
```

The check shares its comparison with the report. It tries each program
with an editable literal and two generated edits. A program can be unfinished
or fail a test as written and still agree. A parse failure, crash or step
limit prevents comparison and fails the check. If only the cached run
crashes or fails to finish, that itself is a wrong result.

A failure names the program, the edit and what differed. Check what
`EvalInfo` recorded around the edit and which entries `IncrEval` replayed.
`bench/sameResults.re` also serves the incremental laws in `test/evaluator/`.
Those cover generated programs and, in the full suite, up to three other
edits per corpus program.

To check that the comparison catches a stale result, `make test-perf` also
runs `--stale` on `bench/stale/`, replaying the original result after the
edit. If you change a diagnostic, inspect the diff before running
`dune promote bench/stale.expected`.

## The performance report

Run the same comparison as CI with

```sh
bench/perf-compare.sh "$(git merge-base HEAD origin/dev)"
```

The check runs on ready pull requests into `dev`. A branch whose base
becomes `dev` is measured at its next push. To repeat it or to run it
earlier for a same-repository pull request, use **Run workflow** or `gh workflow run perf-report.yml -f pr=NUMBER`. The job
summary shows every stage. The PR comment leaves out unchanged stage
counts. Both put regressions first and fold improvements under **Better**.
For example, if only `sum-type/cold/read` does 10% more work, it leads
both reports. A comparison of a build with itself should have no worse
or better rows. A significant change is advisory. The required checks
above still apply.

### What decides

The report checks each line separately. A change to `rich` alone can show
up even if all other programs do the same work.

* **Stage work** uses V8 block counts. A change of at least 1% in either
  direction (`BLOCK_PCT`, before rounding) or a missing head count is a
  finding. If a benchmark raises, its error gets one row and the other
  benchmarks still count.
* **Evaluator steps** supplement the stage measurements across the corpus.
  For each cold run and each incremental run, the difference must reach both
  1% and 20 trampoline steps (`WORK_PCT` and `WORK_MIN_STEPS`). Reuse counts
  help explain a change.
* **Failures** matter independently. A program that ran on the base and
  fails on the head, including exceeding the step limit, is a finding.
  So is a head counter that crashes or times out where the base finished.
  A wrong result with the evaluator cache fails the job even if the base
  has the same bug. See [Stale results](#stale-results).

There is no timing fallback. A slow run, a change in the ratio of incremental
to fresh evaluation times, or a missing timing sample cannot trigger an alert.
Even identical builds have differed by 26% in time.

### What each line measures

`bench/hazel_bench.re` runs the same stages for counting and timing.
`bench/scaling/count_work.js` starts precise block coverage **before** Node
loads the bundle. It counts function entries, loop iterations and branches
inside the bundle. A recursive function compiled to a loop might have just
one entry. Counting blocks also sees the work inside that loop.

As in the scaling check, the optimizing compilers and bytecode flushing are
off and the random seed for syntax ids is fixed. Each editor program, `rich`,
list pastes, tuple pastes, `type-name` and `eval-bench` get separate processes
so their memo tables cannot affect one another. Up to three counters run at once.
Each benchmark first runs once uncounted. That run does the work that is done
once for all programs, such as what is found of the builtins' types when a
program first needs it, so a count does not depend on which benchmarks ran
before. Warm-up runs skip coverage snapshots and heap samples. The counted run
reads its program anew, with fresh ids, so its own work is still cold. Use the
same Node version and compiler flags on both sides.

The editor programs include `let100` and `let500` plus four examples.

* `labeled-records` maps a cost function over 25 records and calls it
  with reordered arguments.
* `module` defines 50 members and uses ten of them.
* `sum-type` matches all 25 constructors, using the scaling check's generator.
* `nested-functions` chains seven annotated functions, each six levels deep.

The harness reports these names with the `rich` sample. The smoke test
checks that every stage runs and compares the filters with an unfiltered
run. A complete editor program with static errors is reported as skipped.
The intermediate state between deletion and insertion can have holes.

| Input | Stages |
|---|---|
| Editor programs and `rich` cold | Read text into a zipper, make the term, run statics, then build syntax from that statics result. The statics pass can reuse the term. Syntax includes measuring layout for display. Browser painting is outside the harness. |
| Editor move and edit | Count move, delete 0 and insert 1 separately, with statics and syntax already prepared. Refresh both between keystrokes outside the count. After the move or replacement, measure statics and syntax on the changed zipper. |
| Editor evaluation | Before the edit, evaluate and save the cache. After the edit, evaluate with that cache and the edited program's ids. Both use the worker's yielding evaluator. |
| `rich` completion | Complete a partial module member after statics. The cold program also exercises polymorphism and exhaustive matching. |
| `type-name` | Type the first two letters of a name, alone, after `1 + ` and after `true && `: the insertion, statics and the suggestions for each letter. |
| Paste | Paste a list or tuple of 64 or 256 items into an empty editor, then make the term. |
| `eval-bench` | Evaluate `bench/eval-bench.hz` normally and with incremental recording enabled. Parsing and statics are outside these two counts. |

`bench/perf_work.re` measures cold steps on each `.hz` in `hazel-programs/`
and on `bench/eval-bench.hz`. `bench/perf_incr.re` also measures tutorials
(the solution, otherwise the code) and two generated edits. It changes the
last number or string literal, keeping ids. The generated examples change
an early literal or wrap it in an addition, leaving a second chain reusable.

For each edit the harness seeds the cache on the original, then compares
independent parses of the edited program with and without the cache.
The harness checks the final value and every test result before counting
steps separately. It lists programs without a literal, with zero scratch
steps, unfinished results or failing original tests separately. A base
with more static errors than the head may have read a different program.
Its counts are excluded, while crashes and wrong results on the head
remain visible.

### Why 1%

We calibrated release build `0e607e9943` on Node 24.22.3. All 20 comparisons
of the build with itself gave no flags.
All 41 block counts matched exactly. Changing a diagnostic and passing
the zipper through an opaque identity left the counts unchanged on
`let100`, `let500` and `rich`. The 1% threshold allows for small changes to
generated code. It applies before rounding, with no minimum block count.

Running statics twice added 3.09–4.47% to cold statics,
4.18–4.67% after an edit and 51.21–51.36% after a move. Even the smallest
increase was over three times the threshold.

We measured four changes separately by hand. The last two rows show the
same change. CI checks smaller versions with `BlockCoverage` in
`bench/test_perf_report.py`.

| Change | Stage | Before | After |
|---|---|---:|---:|
| Run statics twice on the same zipper | `let100/cold/statics` | 343,907 | 359,294 |
| Add 100,000 loop iterations inside one call | `let100/cold/statics` | 343,907 | 543,907 |
| Compute the completion context twice, only on `rich` | `rich/tydi/completion` | 324 | 460 |
| Copy eight list items per trampoline step instead of one | `let100/edit/eval` | 529,202 | 762,646 |
| Same copy change during re-evaluation | `let100/edit/re-eval` | 533,926 | 671,538 |

### What is only information

The summary shows Node's `heapUsed` after a full collection at every stage.
It includes the bundle, caches and everything else still reachable. In the
calibration above all 41 stages stayed below 0.1% spread. The widest was
0.00925% for `eval-bench/plain` (28,377,584 to 28,380,208 bytes).

To recalibrate, run `bench/perf_report.py` with the same release build for
`--base-bundles` and `--head-bundles`. Use separate `--out` directories and
compare the `heap` entries in `raw/blocks-*.json`. CI counts once per side.

Timings use unprofiled processes, by default one warmed run per side.
Rounds alternate the starting side and report median times. Incremental
timings exclude parsing and statics. The median ratio uses the same programs
on both sides. A ratio below one means the cached run took less time.

### How to time by hand

Use a quiet machine to investigate garbage collection, native string
operations or hashing. These can cost more without executing more JavaScript
blocks. Run

```sh
bench/perf-compare.sh --time "$(git merge-base HEAD origin/dev)"
```

The one-minute load limit is 2 before building, before each sample and
after each experiment. After building, the command waits up to five minutes
for load to settle.

It compares the base with itself, then base with head, reversing the order
each round. Each experiment defaults to five pairs. Each sample runs in a
fresh Node process after warm-up. Use `--rounds 10 --reps 3` for ten pairs
of three-run medians. A failed or incomplete experiment stops the comparison.

Each line gives the base/base median difference and range, then the
base/head medians. The answer is **no difference seen** unless the ranges
of the two builds are disjoint and the absolute percentage change exceeds
all three limits — 5%, twice the base/base percentage difference and twice
the full base/base range as a percentage of its median. The raw samples are
under `_perf/timing/raw`. This mode never writes a CI verdict.

### How the comparison is built

`bench/perf-compare.sh` checks out the base ref under `_perf/base` and removes
that worktree on exit. You can also give it an existing checkout. It restores
that checkout's harness files afterwards. It builds release JavaScript
bundles using the head's harnesses, toolchain and lock file for both sides,
and runs both on the head's inputs. A dependency bump therefore needs a
separate comparison with each revision's own toolchain.

If a harness cannot build on the base, the script tries the base's own
version and notes the substitution. A base without block coverage leaves
that comparison incomplete. The job fails if the head cannot build a harness,
the base cannot build either version of a harness it has, or the builds have
harnesses but nothing could be compared. A base from before a harness
existed is allowed.

The report goes to `_perf/report` or `--out DIR`. See `report.md`,
`report.json`, `comment.md`, `significant` and the build logs. Use
`--timeout SECONDS` to limit a harness run. The `--incr-rounds` and
`--incr-reps` options control repetitions over the corpus.

On same-repository pull requests the workflow updates one comment when
it finds a significant change or could not measure anything. Only a
complete, successful comparison can resolve an earlier finding. A draft
marks the comment out of date. Forks get the job summary only.

To inspect a single family or run the tooling tests locally, use

```sh
dune build --profile release ./bench/perf_work.bc.js ./bench/perf_incr.bc.js \
  ./bench/hazel_bench.bc.js
node --expose-gc --stack-size=8192 -r ./bench/scaling/count_work.js \
  _build/default/bench/hazel_bench.bc.js --filter rich --out rich.json
python3 -m unittest discover -s bench -p 'test_*.py'
node --test bench/test_perf_comment.js
```

Python skips checks for unbuilt bundles. CI retests the report harnesses
with `PERF_INCR_BUNDLE` pointing at the head's incremental bundle.

## Test times

The separate **Test times** check watches the cost of the quick suite itself.
`bench/test_times.py` reads build CPU times from `_build/trace.csexp` and
per-test times from `haz3ltest`. It saves the measurements with the run as
`test-times-<machine>-<commit>`. When dune reuses a test result, there are
no test times to compare, only the build.

GitHub machines vary in speed. To estimate the run time on a common machine,
the check uses the instructions counted by `perf`. For the build, modules
with identical compiled output indicate relative speed. A cached module
keeps its original compilation cost.

**Test time limits** in `Fast checks` enforces `TEST_LIMIT_S` for one quick
test and `MODULE_LIMIT_S` for compiling one module. Lower a test's case
count or mark it `Slow`. Split a large list of tests across modules. Explain
any exception in `KNOWN_TESTS` or `KNOWN_MODULES` and remove stale exceptions
when the check warns.

The total never blocks a merge. **Test times** compares with the merge base
or the closest earlier `dev` commit with measurements for that machine type.
The check goes grey when a total changes by more than `TOLD_PCT` percent
and more than twice the spread. Its summary separates new tests from slower
ones and names quick tests that exceed 1.5 times `SLOW_TEST_S`. Forks get the
tables in the **Compare test times** job summary.

## Scaling benchmarks

A small program can hide a change in growth rate. For example, nested
`let`s once required 4^depth passes (#2603). The scaling check runs
families of programs from `bench/scaling/families.re`, doubling the size
`n` through each family's largest size.

For each program, `bench/scaling/scaling.re` counts parsing, making the term,
statics with elaboration, syntax, cold evaluation, editing and re-evaluation.
The edit types a digit in the middle of an open program through
`Editor.Update` with the previous state. Re-evaluation uses the cache from
the cold run. Families can measure just statics
(`statics_only`). In `poly placement`, doubling both binders and leaves
exposes a walk of the expression per binder as quadratic growth. Keeping
either fixed would hide that product. Families that grow a value while
keeping the text size fixed can measure just evaluation (`eval_only`).

The `spaces before an operator` family measures formatting alone, with one
piece per space between `1` and `+2`. The three hole chains (expression,
pattern and binder) measure just the Menhir parse.

The `probe display` family starts with values. It varies the number of
samples at width 20 and the width of lists of numbers, strings and records.
It also varies list length at width 20. That last check expects constant
work on redraw, after the first display has counted the linked list for its
exact omission marker.

The runner uses the [same V8 counter](#what-each-line-measures) as the
report. It runs each family in its own process after checking that the
counter sees loops. The same startup check limits `FastParse.of_text` to
380,000 V8 blocks on the graph module shared with Test_FastParse. Typing
the text character by character can also reproduce it but exceeds the budget.
It also guards a cache hit on a caret move. When the
caret moves across `x` in `let x = […] in x`, making the term again must
take at most twice as much work for a shared 500-item list as for 50 items.
The same limit applies to saving and looking up the first occurrence of
`x` in a proof of `(x, (x, …, x))` as the inner tuple grows.
And reading `n` definitions that all lack their `in`, as after an edit, must
grow like `n`: the families hold finished programs only.

**The growth rate** is the `k` for which `a + b * n^k` passes through the last
three sizes. Including the fixed cost `a` lets small programs show their growth.
The fit compares successive increases. A final increase of at most 1% counts
as flat. If only the preceding increase is flat, dividing by it magnifies small
changes in map lookup depth. With five sizes available, the check then fits
every other size (two quadruplings), keeping the exponent of the last
doubling alone as a lower bound. Where the counts also fall from one size to
the next by as much as they rose before, only the last doubling counts.
A stage fails when `k` exceeds its expected exponent by more than
`tolerance`. The default exponent is 1 for linear growth. The fixed-width
probe redraw expects constant work. The general editor families include a
whole statics and syntax refresh after edits. A stage far past its limit
stops the family early to catch exponential growth quickly.

Run `dune build @scaling` for all families. To see each count for particular
families, name them on the command line.

```sh
dune build ./bench/scaling/scaling.bc.js
node bench/scaling/run.js _build/default/bench/scaling/scaling.bc.js \
  "let chain" "nested lets"
```

### Checking one edited definition

Each key must cost at most 105% of a whole check in V8 blocks. The
`--keys` cases insert `2`, insert `3` and delete `3` in the first and last
definitions of `EditorWork.let_chain(500)`, a module of 400 integer
bindings ending in `M.x399`, and four chains of 500 functions. In those
chains every fifth function calls the preceding one. The chains use
inferred or written types, or are members of a module with or without
a signature. One more case makes a parameter use into a free name in
the first body. The original all-call chain is also checked at the start.

The binding count measures entries into Statics’ let binding rule.
The two insertions in a function body or final definition must each
check one binding and save work. In modules the outer binding of M
counts once more. The deletion must find the completed answer in the
bounded memo and check zero bindings. The two insertions in the first
integer binding may still change every following scope.

Run just those cases with

```sh
dune build ./bench/scaling/scaling.bc.js
node bench/scaling/run.js _build/default/bench/scaling/scaling.bc.js --keys
```

Each engine starts in its own process. The cold check populates its own
memos and is reported separately. Counting each following check starts after
the editor has read the changed semantic term and includes assembly of
the Info map and elaboration. The limit applies separately to each edit.
`@test-perf` includes these checks.

The scaling driver also switches Auto Probe from Off to All on 128 and
512 lines of the form `let x0 = 1 in`, ending in `0`. It checks that each
size produces at least as many probes as definitions. The second statics
pass, including indexing the changed probes, may use at most six times as
many blocks for four times as many definitions.

### Sampling keystrokes in Chromium

Build each checkout with `dune build --profile release src` so the site
includes `index.html`. Serve each `_build/default/src/web/www` on localhost.
With Chromium and Node's `playwright-core` available, use the new checkout's
`bench/scaling/typing.js` and scaling bundle for both sites.

```sh
dune build bench/scaling/scaling.bc.js
node bench/scaling/typing.js --actions _build/default/bench/scaling/scaling.bc.js \
  "$BASE_URL" "$HEAD_URL" 1000 module chain
```

Both samples evaluate to zero. Wait for that result to settle after the paste
before measuring the letter and Enter. A pending result can still show the
previous value.

### When it fails

The diagnostic gives the family, stage, counts and factor for each doubling.
Look for repeated work such as looking up each list element by index,
rebuilding a map at every level or analyzing the same definition twice.

If the growth is unavoidable, record the stage in `known` in `scaling.re`
with a comment explaining why. Use the lowest whole exponent that passes.
For exponential growth, stay close to the measured fit so a worse base
cannot slip through. If a stage improves by a whole power, lower its entry
or remove it when the default suffices.

### Adding a family

1. Add a name to `Families.all` in `bench/scaling/families.re`. Reuse an
   existing generator for `text(n)` where possible. Set `edit_after(n)`
   to text ending near the midpoint where the check can type a digit.
   Set `probed` to choose whether to probe everything. Set `by_typing`
   to use `Parser.to_zipper` directly instead of the slide loader.
2. Vary one dimension at a time so you can tell, for example, whether
   length or depth causes the extra work.
3. Run the family by name. Each doubling should approach a factor of two.
   Choose a power of two for `largest` (usually 64) that lets the fit settle
   and keeps the run to a few seconds.
4. Report excessive growth and record any needed exception in `known`.
