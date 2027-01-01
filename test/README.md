# Hazel Test Suite

This directory contains the test suite for the Hazel project.

## Overview

- **Test Framework:** [Alcotest](https://github.com/mirage/alcotest)
- **Execution:** Tests are run via `make` commands or the `run_tests` script.

## Random Programs and Edits

A property-based law about programs that run draws them from `Programs.re`: well
typed programs that end, with options for what a law must leave out or wants
besides, and smaller ones when it fails. `ProgramEdits.re` edits any program as
a person does, ids kept, and puts probes on it. If a law misses a fault as no
program or edit has the shape, add the shape there: every law gains it.
`QCheck_Util.arb_exp_full` draws from the whole expression grammar and `arb_exp`
larger expressions, most of them ill typed. On both `Test_Statics_Properties`
checks that statics finishes, that an elaboration has its program's type and
that each part alone has the type recorded for it.

### Random editing

Typing a spelling one key at a time must keep its text, allowing indentation
after a newline. Each key and subsequent edit must leave the caret and both
selection ends in bounds and the pieces with valid ids.

`EditorKeys.re` gets the actions of Mac and PC shortcuts from
`Web.Keyboard.handle_key_event`. It supplies the other commands, paste
examples and walks too. Add a new named key there if one gets a binding.
Character keys cover printable ASCII and examples of other graphemes.
`Test_EditSequence` handles the clipboard, history and Tab on a scratch page.
Use its player for commands that need the state left by earlier keys.

Run the two groups and read the counts after the tests with

```sh
HAZEL_FRESH=1 QCHECK_SEED=42 bash test/run_node.sh test '^Editor keys$|^Round-Trip: Fuzz$'
```

The full `Editor keys` run shuffles the commands among spellings from
`Test_TypingOrder`. Each row must occur at least once. A spelling counts
after the last key and the text check. This covers each form family and
atomic form, including spellings whose delimiters stay separate. Recognition
of the form is a different question for the typing tests. Keys and actions
count attempts, including declined edits. Shortcuts with the same effect
share a row. The separate cases on an unfinished tile, a text area and a
probe require the commands to be accepted. The quick case types a module
with a comment, then tries a random gesture.

### Specialized generators

The specialized generators keep inputs or relationships that these laws need.

- `Test_DynamicType` puts a terminating expression from `QCheck_Util.gen_program`
  behind a parameter with a type hole. Filling ordinary annotation holes keeps
  marks, result syntax up to that edit (including constructor types) and the
  operand positions of visible cast failures. The edit skips module receivers.
  Both readers must recover mixed types from editor and diagnostic text.
- `Test_RoundtripFuzz` draws editing actions on segments. `ProgramEdits` works
  on terms.
- `Test_ImplicitQuantificationLaws` shares `Quantified` with `Programs`.
  Its laws need the explicit and implicit forms of a definition.
- `Test_LabelSoundness` draws related programs with labels or types changed.
  `Test_LabeledLiteral` knows which labels a literal should be refused for
  in expression and pattern positions.
- `Test_Evaluator_ListTypes` hides parts of element types with `?`.
  `Test_Evaluator_Casts` draws chains of casts through `?` and values that
  fit or fail them, using `Test_Statics_TypeEquality`.
- `Test_Stepper_TypeNames` forces type variables and aliases to compete
  for the names `a` and `b`. `TypeScopes` tracks what a type name refers to,
  including in theorem statements and type holes. `Test_Statics_AlphaRenaming`
  draws paired renamings of values, types and facts. `Test_ProofCtx` checks
  which facts and variables survive shadowing inside functions and modules.
- `Test_Statics_Let` draws recursive groups and partly annotated labeled
  programs, including ill-typed ones, to compare passes of the checker.
  It checks that an eager call in a sibling sees only the outer bindings,
  even in a field that a projection discards. Looking up a recursive name
  there would start evaluating the same unfinished tuple again.
  `Test_Statics_FunctionSugar` pairs each definition with its desugaring.
- `Test_Statics_ElabTypes` reads the type from the elaborated term for an
  exact comparison. The general elaboration law compares types up to aliases,
  recursive unfolding and closure of open tuple slots.
- `Test_Statics_Binders` checks that each independent recursive function
  beside a closed value or hole gives what it gives alone. The call alone must
  produce an integer and both programs must have no errors. This comparison
  leaves out conflicting labels and casts. Two laws draw mutually recursive
  functions beside an integer. Changing that entry preserves the functions’
  results and marks. Binding the functions separately preserves all results.
  The other laws also draw binders
  with several types and compare the plain `let`, the recursive one and the
  `fix` that it makes.

## Checking by definition

After each edit, undo or redo the editor must agree with a whole check of
the completed term. Run the `Types by definition` group. `WholeCheck`
fixes the source ids and compares the two answers with one correspondence
for generated ids. It forces type messages and label offers. It checks
every Info, including its contexts and ancestors, the ordered errors and
warnings, probe targets and the elaborated program. The comparison visits
shared data once per pair of nodes in the JS test bundle.

The histories come from `Test_EditSequence`, neighboring expressions and
members from `EditorPrograms`, and completion edits from `Test_TypingOrder`.
`ProgramEdits` also edits `Programs` and the hidden clients of
`Test_ModuleNameLaws` directly, keeping sites when definitions move.
These two laws check probe-only draws too and count only traces where
undo changes the program. The idle-frame case checks that the next edit
reuses an unchanged definition. The nested type cases count reads of
shared entries. The Auto Probe work bound runs with the scaling checks.
Evaluation and probe samples are checked on selected running examples.
The statics law itself applies to incomplete and ill-typed inputs too.

Start at `CachedStatics.from_term`. Only the last completed walk of the
live editor is a candidate. `Statics.exp_step` continues a chain and
`DefinitionWalk.prepare` checks a binding before the rest, then finishes
it once its uses are known. Module signatures, shadowing and disputes
remain in the module rule. The next binding can reuse work when the
input scope is shared. After a changed extension the rest uses the
ordinary rules. There is no replay of reads across different scopes
and no worker protocol in this check.

## Type binders and constructor arguments

* Substituting a type keeps its free variables free. In
  [AlphaRenaming](statics/Test_Statics_AlphaRenaming.re) the two spellings
  give the before and after of replacing a by b under a binder named b.
  The generator writes that binder as c on the right. It draws syntax,
  including ill-kinded types. It leaves out open signatures, which must be
  closed before substitution.
* A constructor gets the arguments written in the call to its declaring
  family. [ImplicitQuantification](Test_ImplicitQuantificationLaws.re)
  compares each elaborated application with an explicit one, including
  unused parameters and a recursive payload with reversed arguments.
  Both programs must check. This tests known arguments supplied by the
  expected type, leaving inference without an expected family to examples.
* A hole cannot make two agreeing types disagree.
  [TypeEquality](statics/Test_Statics_TypeEquality.re) counts the pairs
  that met and how many of those changed when parts became holes.
  A definite disagreement after agreement always fails.
  If the original comparison stops, the test counts the pair separately.
  If comparison stops after adding holes to a pair that agreed, independent
  unfolding must also run out of room.

## Inspector and ExplainThis

At every caret after an edit, the bar and ExplainThis should answer about the
indicated piece. [InspectorEdits](Test_InspectorEdits.re) renders both, including
on a selection or unfinished syntax. It uses the read-only cursor. Quiver has
its own [implied hole tests](Test_ImpliedHole.re).

[ExplainThis](Test_ExplainThis.re) checks answers at every static map key,
including the labels and values at equals signs, and clicks the numbered links
of partial calls. [ContextInspector](Test_ContextInspector.re) follows every
visible variable row to its binding and checks order and type. The random
context law draws Int and Bool variables. Aliases have separate examples.
[ProblemCollection](Test_ProblemCollection.re) checks row targets in both
layouts and the error from a table after elaboration. These tests read the
virtual DOM. They do not measure browser layout or scrolling.

## Progress and preservation

Every step preserves the program's type. When evaluation stops, the result
must be a value or have a reason to stop. In a fully static program the only
such reasons are an undefined operation, as in `1 / 0`, or a proposition, which is not computed. This stronger guarantee
requires no errors or holes and no gradual types in the source, elaboration
or builtins used. A complete program with an explicit dynamic type can still
fail a cast.

Start with **The properties** in [Test_TypeSafety.re](evaluator/Test_TypeSafety.re).
The laws check the elaboration, the stepper, the evaluator's result and its
probe samples, including discarded results and individual `test` calls.
Each edit starts from the original program. The laws check its steps too,
and run the evaluator with the original cache.

The elaboration checks every argument. After a step a call checked at
`?` may reveal incompatible types, as in
`let x : ? = int_of_string in x(true)`. The call still has to keep its
result type, and the unsatisfied demand for a string explains the stop.
A constructor stores its argument as data, so the payload must still
have the declared type. In a fully static call the types must agree too.

[Final.re](evaluator/Final.re) looks for a hole, a failed cast or unboxing,
a static error at the operation, an unbound name or an undefined operation.
It checks all strict operands. [FinalPattern.re](evaluator/FinalPattern.re)
checks which fields, tags and literals a pattern can observe. If every
alternative definitely rejects a value, the displayed result must show
a missing case at that very match, binding or function. The judge checks
any reported rejected value against the scrutinee.

A failed cast must also have a visible mark on its operand or the
offending label. In `let t : (?, ?) = (1, 2) in let (a=_, _) = t in 1`
the value of `t` has no field `a`. The result marks `(1, 2)` even with
casts hidden. A failed cast on a folded function marks the fold. The
result uses the type of the value itself, since checking against the
demand again can supply missing labels or an implicit type abstraction.
The judge checks where the result editor can draw each required mark
using the default settings. A visible hole needs no extra type error.

An undefined operation such as `1 / 0` must become an error hole with the
error that its operands explain, and the result must show that very error at
the operation, also in the body of a function.

[FinalOps.re](evaluator/FinalOps.re) checks the data required by a primitive
and the operands of an error. None calls the evaluator to decide finality.

Both edit streams include incomplete programs, modules and builtins. Each
draws 80 programs with one edit each. Most programs show one result.
About one draw in twenty shows every result together. A fifth of those
use the largest size. More seeds or `QCHECK_LONG=1 QCHECK_LONG_FACTOR=10`
increase the number of independent programs and edits.

Another 18 draws call a function just below, at and above a literal.
The function matches a constructor with an unknown payload type and
uses the signed difference from the literal as a divisor or exponent. This
checks accepted and rejected values alongside defined and undefined
operations. These short programs must finish within both limits.

In a full run the stepper follows one path for up to 512 steps while the
term fits in 3,000 expressions. About a quarter of draws choose at random
among all offered steps. The rest take the first. A failure reports the
seed for replaying the choices. The report counts steps, choices beyond
the first, traces to the end and stops at each bound, separately for
originals and edits. Evaluation has its own 100,000-step limit. Programs
drawn by `Programs` must return within that limit. The statics generator
`Test_Statics_Let.gen_labeled` can draw a recursive call with no base case,
and an edit can introduce one too. If either runs past the limit, the law
checks its step prefix and counts the missing evaluation separately.
Only returned results count as compared.

## How to Run Tests

### 1. Using Make

- **Run all tests (including slow and property-based):**
    ```sh
    make test
    ```

- **Run only quick tests (skip slow/property-based):**
    ```sh
    make test-quick
    ```

- **Run the performance tests, which neither of the above includes:**
    ```sh
    make test-perf
    ```

### 2. Using the run_tests Script

The `run_tests` script builds with dune and then invokes the test runner,
forwarding any CLI arguments. Skipped test (`[SKIP]`) lines are hidden by
default; pass `--show-skips` or set `SHOW_SKIPS=1` to include them. Use this
when you need to filter tests by group or number:

- **Run all tests:**
    ```sh
    ./run_tests
    ```

- **Run all tests in the "Statics" group with quick output:**
    ```sh
    ./run_tests test 'Statics.*' -q
    ```

- **Run only test 19 from the "Evaluator" group:**
    ```sh
    ./run_tests test 'Evaluator' 19
    ```

- **Include `[SKIP]` lines in the output:**
    ```sh
    ./run_tests --show-skips test 'Evaluator' 19
    SHOW_SKIPS=1 ./run_tests test 'Evaluator' 19
    ```

- For more CLI options, refer to the [Alcotest documentation](https://github.com/mirage/alcotest).

### Replaying one late-result history

```sh
QCHECK_SEED=42 ./run_tests test '^Late results$' 0
```

Case 0 plays just that number's history. For the full law, omit `0`.
Each random case of the full law prints its own **history seed** on failure.
Use that number in the command above to replay the original history. The
failure also shows the shorter list of steps found by shrinking. For
example, seed `155998191` replays the Caret probes on the theorem exercise.
It also runs as a named regression. The quick law only replaces a short
test by its own text across a queued or finished run.

`LateHistory` draws both the edits and the schedule. `PlayedWorker` intercepts
the actual requests sent to `postMessage` and plays the evaluator's answers
through the worker client. `Hear` receives a message, `Apply` runs the actions
it scheduled, and `Again` repeats a delivery. Indices start at the newest
entry and wrap. The deadline fires if the live worker never answers.
`Drain` fires any outstanding check and delivers the remaining answers.
`FreshPage` starts with the same source zippers (including probe targets)
and empty caches. A scripted failure is checked on both pages before retry.
Both pages give the evaluator a deterministic deadline of one million
transitions or 100,000 term nodes built per cell. Copying a large value
into a probe can take many nodes in one transition.

After each step a cell on Running must have a live request, a queued
terminal reply, or a deferred check with a timer. We generate both
an edit that overtakes a run and a probe pin that lets the run finish
before undo. The coverage count is for histories where undo restores
a request with no way to finish and the action is not an edit. We
measure this before Calculate can replace it. Undoing an edit can
also recover via the typing timer.

Delivery counts are per cell message. A late message arrives after an edit, a
crossed one after a reply to a newer request. A message can count in both.
`twice` counts repeated deliveries, `never` counts withheld replies, and
`after deletion` counts deliveries whose slide or exercise cell is gone.

### 3. Running in Parallel

The full and quick suites are split between Node.js processes, each running
every Nth test case. Only a summary, the logs of failing shards and the names of
all failed tests are printed; each run keeps all its logs in a directory under
`_build/haz3ltest-shards/`.
Alcotest numbers the cases of each shard separately, so to rerun a failure use
the `./run_tests` command printed after it, which includes any `QCHECK_SEED`,
`QCHECK_LONG`, `QCHECK_LONG_FACTOR`, `QCHECK_COUNT` and `HAZEL_FRESH` in effect. With
`--show-skips`, the `[SKIP]` lines of passing shards are printed too, with each
shard's own numbering.

`QuickAndSlow.law` divides a slow law's draws among numbered test cases.
Each part has a seed derived from `QCHECK_SEED`, independent of the number
of processes. Aims are summed and checked once per law. The rerun command
selects one part for a counterexample or all parts for a missed aim.

A shard that crashes before its JUnit report is complete fails the run. The
merged report then has a failing entry for it, `every shard leaves a complete
report`, with its exit code and where its log is. The printed totals count only
the tests that were reported, and are followed by the number of such shards.

- `HAZEL_TEST_SHARDS=<n>` sets the number of processes. The default is
  `DUNE_JOBS` if that is set, otherwise the number of cores, up to 16. Either is
  lowered to one process per 3 GiB of memory available when the run starts, as
  each peaks at about 2.8 GB. That is `MemAvailable` on Linux, and the free,
  inactive and speculative pages of `vm_stat` on macOS. If neither can be read,
  the limit is 4 processes.
- `HAZEL_TEST_SHARDS=1` runs everything in one process with Alcotest's full
  output. So does passing `run_tests` any argument other than `--show-skips`,
  `-q` or `--quick-tests` (Alcotest has no `--quick`).
  Arguments or `ALCOTEST_*` variables that Alcotest rejects fail with its own
  exit status, 124, or with 1 if the run was split. A run that starts no test
  fails too, unless it asked for `--help` or a list. One shard of a split run
  may start none; the run then fails only if no shard ran a test.

Dune keeps the result of a `dune build @test-quick`, `@runtest` or `@test-perf`
that passed and gives it again, without a word, unless a file or a setting that
changes the result differs (`test/dune` lists the settings). To run any of them
again although nothing did, set `HAZEL_TEST_RERUN` to a value not used before,
as in `HAZEL_TEST_RERUN=$(date +%s) make test-quick`; dune's `--force` reruns
only `@test-perf`. A kept result restores the JUnit report (`junit_tests.xml`
from `runtest`, `junit_tests_quick.xml` from `test-quick`, both in
`_build/default/test/`) but writes no coverage.

In CI, Fast checks can reuse Dune's cache on the self-hosted runners.
Coverage and the nightly run set `HAZEL_TEST_RERUN`. For Full tests, four
machines run the built suite directly. With `HAZEL_TEST_SHARDS=16`,
`bash test/run_node.sh --ci-part 1/4 full-reports` runs shards 1, 5, 9 and
13. The Full tests job gathers all 16 reports, checks each law's aims once
and combines coverage when enabled. A failed or missing part fails the job.

State that outlives a test, such as a global cache, is only shared with the
other tests in the same shard, so a test must neither rely on an earlier one
having run nor break if one has. Coverage can differ by a few points between
shard counts for this reason: some lines only run when an unrelated test has
already filled a cache.

### 4. Scaling QCheck Counts at Runtime

Every QCheck property test declares a `~count` in source, but those counts can
be multiplied at runtime via environment variables — no source edits needed:

```sh
QCHECK_LONG=1 QCHECK_LONG_FACTOR=10 ./run_tests test 'Statics.Properties'
QCHECK_LONG=1 QCHECK_LONG_FACTOR=100 make test
```

- `QCHECK_LONG=1` enables QCheck's "long" mode in `QCheck_alcotest`.
- `QCHECK_LONG_FACTOR=N` multiplies every test's `count` by `N` while long
  mode is active.

Useful when chasing rare counterexamples without bumping the per-test
defaults (which would slow down regular CI/dev runs).

Other useful QCheck env vars:

- `QCHECK_SEED=<int>` — reproduce a previous run by reusing its random seed.
  `run_node.sh` sets it to 42 if it is unset, so local runs and CI's Full tests
  draw the same cases every time. Each process prints the seed when it starts.
- `HAZEL_FRESH=1` — draw from `QCHECK_SEED` also for the laws that are
  `~fixed` (`QuickAndSlow.law`). Those say what is not promised, as of the prints
  of unfinished programs. They are held at one seed and count, whatever the run's.
- `QCHECK_VERBOSE=1` — print each generated case.
- `HAZEL_LAW_PART=i/n` — check only this part of a slow law's cases
  (`QuickAndSlow.law`), so that `n` processes share what one would check.

When the suite is split, both are printed to the shards' logs (see above), of
which only failing ones are shown.

### 5. The Nightly Extended Run

`make ci-extended` is the whole suite in long mode: it sets `QCHECK_LONG=1` and
leaves `QCHECK_LONG_FACTOR` to the caller, so

```sh
QCHECK_LONG_FACTOR=100 make ci-extended
```

runs every property a hundred times over. The `Extended Tests` workflow
(`.github/workflows/extended-tests.yml`) runs it against `dev` every night with
four new seeds, at factor 25, and at factor 100 on Sundays. This is where new
counterexamples are looked for, since Full tests keeps the fixed seed.

Be aware of what the factor does *not* touch when you size it. Only the QCheck
properties scale, but for the `~fixed` laws; the other `Slow`-tagged tests and the three "stats only"
harnesses in `Test_Statics_Properties` are a fixed floor. Runtime is linear in
the factor on top of that constant, and so falls well short of N times the
normal suite at factor N. To size a factor against a time budget, time the
suite at two factors and divide the difference by the gap between them.

It gates nothing; a red run is a bug report, not a broken build. Each failing
property gets an issue of its own, with later failures as comments, giving the
seeds and the `QCHECK_*` commands that reproduce them locally.

## Architecture

- **`test/small_stack.re`** runs long programs and segments with a small
  fixed limit for nested calls. Use `dune build @test/test-small-stack` for
  all of them. Full CI runs these once via `@test/test-support`. The quick
  cases also run under `@test-quick`. To select cases
  after building, use
  `QCHECK_SEED=42 node --stack-size=768 -r ./test/idb_stub.js _build/default/test/small_stack.bc.js test 'Long scope'`.
  This limit makes a call per binding visible. It says nothing about the
  maximum nesting a particular system supports.
- **`test/dune`** defines the library of all test modules (`hazelTests`), the test executable `haz3ltest.re`, which lists its suites, two dune aliases (`@runtest` for all tests, `@test-quick` for quick tests), and auxiliary executables: `perf_budgets.re`, for the budgets, which the `@test-perf` alias runs together with the scaling check, `runner_standin.re`, for the test of the runner (below), and `cli_page.re`, which prepares editor output for the full-only CLI transcript `test_cli.t` (run via `@test/test-support`). The `Makefile` targets invoke these aliases.
- **`test/run_node.sh`** sets the stack size and loads the IndexedDB stub for `haz3ltest` and `perf_budgets`. Both the Dune rules for these executables and `run_tests` use this script. It also splits the suite between processes: `SuiteShard.re` picks each one's cases and `merge_junit.js` combines their JUnit reports. `dune build @test/test-run-node` tests the two scripts, and `SuiteRunner.re`, which holds what `haz3ltest.re` does with arguments, shards and exit statuses. It runs that on `runner_standin.re`, three cases that start in under a second, and starts `haz3ltest` once.
- **`SuiteRunner.re`** runs Alcotest on `Language.Trampoline`. Alcotest advances to the next case inside `bind`, even when it skips a case. Calling that continuation directly in JavaScript would keep a stack frame for every earlier case. The runner always queues the continuation with `Bind`, even for a completed step. `Junit_alcotest.wrap_test` records each result for the report.
- **`run_tests`** builds with dune, then calls `run_node.sh` directly, which allows it to forward arbitrary CLI arguments to the test runner.

## Test File Structure

- All test files are located in this directory and its `statics/` subdirectory.
- Each file tests a specific module or feature (e.g., `Test_Evaluator.re` for the evaluator).
- Property-based tests use [QCheck](https://github.com/c-cube/qcheck) and are included when running the full test suite.

## Adding New Tests

- To add a new test, create a new file named `Test_<Feature>.re` or add to an existing file.
- List a file that a test opens by path in the `files-tests-read` alias of
  `test/dune`; otherwise a change to that file alone does not rerun the suite.
- Link a new file's tests into `haz3ltest.re`, or into a suite it already runs
  (e.g. `statics/Test_Statics.re`). Dune compiles every file here but links
  only what the root executables listed in `test/dune`'s `test-linkage` rule reach. Both `@runtest` and
  `@test-quick` use `ocamldep -modules` to check for unreachable tests. Run the check and its
  regression tests alone with `dune build @test/test-linkage`.
- Use the [Alcotest](https://github.com/mirage/alcotest) API for defining test cases.
- A `` `Quick `` test takes at most `SLOW_TEST_S` seconds of processor time on CI
  (`bench/test_times.py`, whose check **Test times** names the new and the slower
  ones clearly over it, by half as much again). If yours takes more, look for the cause first: it may wait for
  something to load or be built again, type a text key by key, or take a longer
  program than its point needs. What is slow for a reason is `` `Slow ``, which only
  Full tests run, and a property runs on as many cases as fit in the quick tests and
  on all of them in the full ones (`QuickAndSlow.law`).
- Read a long or a random program with `AtOnce.exp`, unless the test is about
  typing it. `Parser.to_term` types it one character after another, which is
  slow, and often most of a test's time.
- `QuickAndSlow.law` tries a law on a few random cases in the quick run and on
  all in the slow one, which can also draw cases of its own (`~slow_cases`).
  The full run ends with a line for each law showing how many cases it tried
  and how many reached what the law is about (its `aims`). Look at it when
  you change a generator.
- A law about random edits takes its programs from `Test_SelectionEdits.programs` and
  `Test_RoundtripFuzz.label_programs`, and its edits from `Test_RoundtripFuzz.edit_seeds`.
  `Test_UndoLaw.re` runs them on the whole page, with the typing timer, the worker's
  answers, undos and redos.
- A check that a shared helper makes on the programs of many tests adds up over
  the whole suite. `QuickAndSlow.is_quick_run` lets it wait for the full run, as
  `ProgramEntries.check_in_full_run` does.
- `QuickAndSlow.share` looks at one case in a few of its ways in the quick run and in
  all in the full one, and `QuickAndSlow.in_full_run` adds examples there. Use them
  where one case is a whole matrix.
- Utility functions for property-based testing are in `QCheck_Util.re`.
- `Test_TypingOrder.re` compares edits, changed words and out-of-order entry with
  reading the same text whole, from left to right. There are two laws:
  - A finished text is one program, whatever edits led there: its tokens, forms,
    sorts, holes and term are those of the text. This has no exceptions. A text is
    finished if every form has its delimiters, every delimiter its form, and any
    two operands an operator between them, which a word is not: `a t b` is
    unfinished.
  - An unfinished program has *hysteresis*: what it is can depend on how it was
    typed, as complete forms keep their delimiters until the text is finished. So
    in `cas x | a => b end` the `=>` stays with its `|`, for the `e` to come back.
    The other tokens are those of the text, and any edit that finishes the text
    gives the program of the first law. The full run prints how often a form kept
    its delimiters; `kept_partners` has examples.

  What is folded counts as one operand, whose text joins nothing beside it.
- `Test_TypingJudge.re` edits random programs in several steps (also cuts, wraps,
  replaced selections and undo) and compares each finished text with what Menhir
  reads. It also checks ids, values, and that accepting what completion offers
  leaves the program that ran. `wrong_offers` and the examples beside it name the
  faults it still lets by: strike one when its example fails.
- `Test_RoundtripFuzz.re` compares a walk with the print of its term. It counts
  walks left out because more than one form lacks a delimiter. It discounts
  spaces held by holes and allows inserted semicolons between lines of a module.
  A failure prints the actions and shrinks both the walk and its pastes.
- Full tests use one fixed seed. `extended-tests.yml` runs the suite every night
  on four new seeds, which it prints. Turn a failure it finds into an example.

## Performance Budgets

`evaluator/Test_PerfBudgets.re` (run by `make test-perf`) fails CI when the
evaluator does more work than its budget. It counts work, not time, so a count is the same on
every machine and run, in two ways: the steps the evaluator's trampoline takes,
and the term nodes it builds (`IdTagged.built`: each term made fresh, copied or
rewrapped, each node built with an `IdTagged.FreshGrammar` constructor, and
each node a `TermBase` `map_term` rebuilds), since a step that copies a whole
value is one step but many nodes.
It holds steps and nodes for:

- a cold run of a small benchmark program (recursion, list traversals, case
  matches),
- a re-run after editing a literal nothing else reads, which must reuse the
  earlier results: it has its own budgets and must also stay under 5% of the
  cold run's steps, and
- a list of labeled tuples passed repeatedly through a typed parameter
  (`typed_rows`), which should cross as itself rather than be copied (#2679):
  a copy costs no extra steps, so only its node budget would catch it.

It also holds the editor to no nodes, and no new statics, for a caret move and
for a key pressed while statics waits, at 100 and at 400 bindings, with and
without `probe_all`: work at every key that nothing needs.

The editor budgets also bound tiles remolded per key independently of
surrounding code size and pieces searched linearly in unfinished forms.

The budgets use `EditorWork.function_calls` to count the editor's calls in
MakeTerm and in the syntax pass after statics on fresh 100-binding programs,
and when pasting a 64-item list. These budgets catch extra passes that leave
the number of remolded tiles unchanged. They allow some variation in hash
table work with fresh ids.

Each budget is a ratchet, and the failure message says which way it tripped:

- **Over budget** means a performance regression. Find it, or, if the extra
  work is legitimate (e.g. a semantics change), raise the budget in
  `Test_PerfBudgets.re` and give the reason in the commit message.
- **More than a quarter under budget** also fails, as a stale budget. Lower it
  in the same change (the message suggests a value), so the improvement is
  recorded.

`make test-perf` prints each count (`PERF …`). The counts can't see a step that
got slower, such as extra work inside one step, so time evaluator hot-path
changes separately (e.g. `hazel bench-eval` before and after).

The budgets and the scaling check (`bench/scaling/`) are the performance tests:
they count work, block merges, and run with `make test-perf`, not with the quick
or the full suite. So does the check that evaluating again after an edit gives
no stale result, on every program in `hazel-programs`. [docs/performance.md](../docs/performance.md) has the table of
what each kind of performance test is for, how long it takes, how to run it and
how to accept a deliberate change, including the advisory **Performance report**.

## Source Maps

The test bundle is linked without a source map, which would nearly double its
size and is read by every test process as it starts. Coverage does not use it,
and node's stack traces name lines of `haz3ltest.bc.js` either way:
`--enable-source-maps` does not take up the map that dune writes. For a tool
that does read it (a debugger, or node's `module.SourceMap` over a CPU
profile), link it in again:

```sh
HAZEL_TEST_SOURCE_MAP=--source-map dune build test/haz3ltest.bc.js --profile dev
```

## Troubleshooting

- If you encounter build errors, ensure all dependencies are installed:
    ```sh
    make deps
    ```
- For issues with Node.js execution, check your Node.js version (>=14 recommended).

## Code Coverage

- **Run tests with coverage instrumentation:**
    ```sh
    make coverage
    ```
  This will run the test suite and collect coverage data.

- **Generate an HTML coverage report:**
    ```sh
    make generate-coverage-html
    ```
  This will produce an HTML file with a coverage overview, which you can open in your browser to inspect which parts of the codebase are covered by tests.

## Continuous Integration

- Tests are automatically run on each pull request via GitHub Actions.
- CI status can be viewed on the repository main page.
- The [junit_alcotest](https://github.com/Khady/ocaml-junit) reports appear in the Fast checks job summary (quick tests) and together in the Full tests job summary.
- Coverage information is uploaded to [Codecov](https://about.codecov.io/) to provide coverage metrics on pull requests.
- The line-by-line report is also kept for 30 days as a run artifact, `coverage-quick` (the `Coverage` job: the quick tests, on pushes to `dev` and to branches with an open PR into `dev`, and when a PR into `dev` is opened, reopened or retargeted to it, unless its head commit has a `Coverage` run already) or `coverage-full` (Full tests: merge queue and `dev` only), except on fork PRs and pre-land runs. It is one Coveralls JSON file, `<artifact>.json`: `git.head.id` is the commit measured (a PR's head commit on a branch push, but the queue's merge commit in the merge queue), and each of `source_files` has a repo path `name` and a `coverage` entry per line (`null`: nothing instrumented; `0`: some code on the line never ran), though the lexer and parser are listed as their generated `Lexer.ml` and `Parser.ml`, whose lines don't match `Lexer.mll` and `Parser.mly`, and the build-generated `src/web/util/CoverageHook.re` isn't in the repo.
  Fetch it with `gh run download <run-id> -n coverage-quick`, finding the run with `gh run list --commit <full-sha>` (workflow `CI`, or `PR coverage` for a PR opened after its last push). If that lists several runs, only one that ran the job, with its quick (or full) tests passing, has the artifact; a run that reused an earlier pass skipped the job. For a commit on `dev`, look for `coverage-quick` in the push's run and `coverage-full` in the merge queue's first.

### Module diagnostic contracts

The module tests cover inspector/sidebar binding links, source diagnostic
counts, CLI messages and original-source spans, and incremental annotation edits.
The CLI tests run under `dune runtest`; to run just those tests:

```sh
dune build src/CLI/cli.bc.js
python3 -m unittest discover -s test/cli -v
```

The alpha-renaming generator includes manifest signatures with internal member
references and nested signatures. Member labels stay fixed during renaming.
Run `./run_tests test 'Statics.AlphaRenaming'` without `-q` to include the property.

### Type members at runtime

Manifest type members survive elaboration and evaluation as inert module
items. Their definitions are normalized in the lexical context at elaboration;
sealing retains the signature's manifest types and hides unexported types (unless
its hole permits extras). Runtime equality still compares only value members.

`Evaluator.Modules` includes the stepper regression from PR #2493 comment
7533270296, checks that every intermediate term is free of static errors, and
checks its final result is `3`. A 500-case property checks the entire manifest
interface after elaboration and every step, plus evaluator/stepper agreement.
Additional checks cover visible type members, polymorphic instantiation,
module-path definitions, sealing, and unchanged value equality.

The synthesis law in `Statics.Properties` checks the elaboration of each
expression on its own, in its recorded context, without an expected type.
It includes modules and signatures. With the numeric mode switched off,
the elaborated operators and literals keep their kinds. The law compares
normalized types up to aliases and recursive unfolding. It counts programs
in which an open tuple hole closed or an implicit type function supplied
binders. See
`Test_Statics_Properties.differing_subs` for those comparisons.
