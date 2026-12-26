# Calls in module paths

I suggest one pull request from `cut/8-calls-in-types` to
`cut/7-hidden-types`, titled **Name a module's hidden type through an
ordinary call**.

A path such as `make_set@<Int>(IntOrd).T` identifies a result type without
running the call. It follows second names for the maker and arguments,
compares explicit type arguments as types and keeps a transparent
ascription. A signature with a hidden type creates a new identity.
Errors identify incompatible paths and suggest a binding for unnamed
results. This change includes both readers, printing, inspector,
completion, examples and the design programs. It introduces no implicit
module search or parameter names in function types.

## Steps

| Commit | Change |
| --- | --- |
| `f284563452`, `0b87f20e42` | Merge the design programs and write the plan. |
| `7df02d99eb` | Read and print instantiations, constants and ascriptions. Distinguish a projection after `@<…>` from float comparison. |
| `c2ad0aab7e` | Check calls and compare their results through names and transparent signatures. |
| `309395d497` | Report both names in a mismatch and the name that leaves scope. |
| `fb760b1e59` | Exercise the inspector and completion. Document the feature and add a reference slide. |
| `00b2051917` | Use a named module's own hidden type at explicit type arguments and enable all 90 programs with real hidden types. |
| `0dda4a815a` | Extend the generators and laws. Keep lower-case argument names out of implicit type quantification. |
| `495f928870` | Keep names when two results leave a local maker. Restrict the editor changes to path syntax. |
| `9ab93cb4ba` | Keep deferred applications of a type member distinct from value calls. Show a named result as `make(1).T`. |

## Decisions

I recommend keeping ordinary application syntax. A module can have both a
type function and a value that makes modules. `Typ.head_and_args` finds the
head even for `M.Res(String, _)(Int)`. Its binding determines which kind of
application is meant. Both parsers have to distinguish `>.` from a closing
delimiter and dot. Menhir's lexer has its delimiter stack and the editor
has its completed form. The round trip law checks the two readers together.

A written call uses the expression checker with the original token IDs.
The inspector and completion use the resulting module path and signature.
When following a checked path later, `Typ.value_path_type` reads the declared
result. There is no body evaluation or second argument checker. A value
argument supplies its own hidden members, using the same operation as
checking a written signature. The argument's checked type comes from
`Info` before erasure.

`ModuleNames` already knows the correspondence between tuples and patterns.
It records constants and function aliases alongside module aliases.
`Typ.same_path` handles both hidden equality and assigning names to results
leaving together. `TypWalk.map_parts` follows names inside a call and
`Typ.leave_scope` looks at the free names of the whole path. A local
maker used at both `Age` and `Int` exposed why structural equality in
the naming pass was insufficient. I recommend showing the path of a call
even for a visible definition while that path is in scope. It lets a
reader trace the type back to the same member in either case.

## Checks

`dune build @check`, `make fmt`, `make ci-check` and `make ci-test-perf`
passed after the last code change. No performance budget changed.
The available capacity was four cores and 6 GB, so the quick run used
two shards. The diff against `d35a9fddbf` adds 806 lines under `src`
and removes 160.

All 90 design programs gave the specified answers. The singleton example
returned `[3]`. The stepper agreed before and after exposing the
representation. The inspector, three completions and reference slides
passed automated checks. I did not try the editor in a browser or run all
unrelated slow tests.

The old syntax generator did not draw call paths. The existing module
generator varied aliases without using them inside a call. The extended
generators cover both, including a maker that leaves scope. I ran the
four laws at seeds 17, 42, 347 and 20261226, with 100 printed paths and
40 cases of each program law per seed. These changes in disposable copies
of the compiled runner each failed the quick law at seed 42.

| Law | Deliberate fault and observed failure |
| --- | --- |
| A printed path reads back | Allow the editor to combine the closing angle with the dot. It failed on `M@<Bool>.T`. |
| A second name preserves the type and value | Skip resolving the call argument's alias. The checker rejected `s.v` at `g@<N>(b).T`. |
| Different modules give distinct types | Ignore the argument when comparing calls. The program returned `7` instead of reporting the mismatch at `t.v`. |
| Exposing a representation preserves the result | Block projection of a defined type. Only the shown version rejected `s.v` and `t.v`. |

The single quick run reported 11,206 cases, 18 skipped and six failures.
The existing kinds law at seed 42 shrank a failure to `M4.N6(_, Int)(_)(_)`.
A deferred application example found the same error. Four tests expected
`Int` where the call now has a name. After the repair and expectation
change, all 279 quick checks in the three affected suites and the call
and hidden-type design suites passed. I did not rerun the entire quick
suite. The call suite took 4.75 CPU seconds including 0.37 for the four
laws. The new inspector and completion checks took 0.96 together. The
longest new quick check took 0.40. These totals exclude changes to
existing cases such as the reference slide check.

## Comparison with dev

I ran `bench/perf-compare.sh $(git merge-base HEAD origin/dev)` once on
`9ab93cb4ba` against `703df124a2`. The output directory was new and
cleanup of existing outputs was disabled. I kept the script's own
alternating timing order. The base lacks the `reused` field in the
incremental cache, so the script fell back to the base's own incremental
harness. That comparison used one round.

These are all seven significant changes, in evaluator steps. The total
over 77 programs went from 3,535,581 to 3,531,716. The merge base
predates the module language and reads the new examples differently.
The lower counts do not establish a speedup.

| Program under `hazel-programs/docs` | Base | Head | Change |
| --- | ---: | ---: | ---: |
| `reference/hidden-types.hz` | 1,568 | 818 | −47.8% |
| `reference/module-signatures.hz` | 3,176 | 2,401 | −24.4% |
| `b2t2/errors-using-tables-midfinal.hz` | 1,539 | 1,217 | −20.9% |
| `reference/modules.hz` | 1,807 | 1,505 | −16.7% |
| `reference/module-calls.hz` | 640 | 599 | −6.4% |
| `reference/adts.hz` | 4,881 | 4,792 | −1.8% |
| `b2t2/errors-malformed-tables.hz` | 1,214 | 1,194 | −1.6% |

Checker medians rose across the edit and cold benchmarks. The timing
ranges overlapped in all cases. No timings, incremental work or editor
call counts crossed the report's thresholds. These are five-round wall
time medians in milliseconds.

| Work | Base | Head |
| --- | ---: | ---: |
| Check 100 bindings cold | 24.2 | 33.2 |
| Check 100 bindings after edit | 21.0 | 27.9 |
| Check 500 bindings cold | 117.6 | 137.5 |
| Check 500 bindings after edit | 127.7 | 173.4 |
| Check mixed example cold | 12.4 | 17.3 |
| Evaluate the benchmark | 604.1 | 595.8 |
| Evaluate with incremental information | 613.1 | 613.1 |

## Comparison with hidden types

I repeated the edit measurements against the immediate base
`d35a9fddbf`. Five pairs ran side by side, three repetitions per
round, one Node process per version. The increase against `dev` did
not repeat here. At 100 bindings statics went from 34.53 to 31.90 ms
and at 500 from 201.11 to 170.66 ms. The 500-binding ranges were
146.88–218.59 and 146.22–214.20 ms. I would not infer a speedup either.
The editor work counts for these edits went from 2,293,841 to 2,294,565
and from 12,298,813 to 12,301,145. Almost all of the increase of 1.4%
and 1.3% against `dev` was present on the immediate base.

I also timed the 74 documentation programs present on both branches.
I used two temporary release builds of the work harness with CPU timers
around `StandaloneProgram.statics_and_elab` and
`Evaluator.evaluate_counting_work_limited`. These omit parsing, term
construction and preparing evaluation information. Each pair ran the
same inputs in parallel with one warmup pass and five timed passes.
I summed the median for each program, then took the median of those
sums over three pairs. Rows can therefore differ from the sum of their
parts. The unit is CPU milliseconds.

| Programs | Checker before | Checker after | Evaluator before | Evaluator after |
| --- | ---: | ---: | ---: | ---: |
| 12 reference slides | 395.57 | 419.72 | 167.11 | 174.07 |
| 62 table programs | 967.08 | 874.83 | 785.84 | 780.58 |
| All 74 | 1,362.83 | 1,294.55 | 952.95 | 954.65 |

**Checking the reference slides got slower in all three pairs**, by
4.7%, 6.6% and 6.0%. The change over all 74 programs went in both
directions. Both versions took exactly 1,317,202 evaluator steps.
Using the benchmark's V8 precise coverage method separately on the
12 slides, checker calls rose from 6,098,625 to 6,178,925 (+1.32%),
and evaluator calls from 3,170,547 to 3,171,029 (+0.02%). Checker
calls rose by 5.09% on hidden types and 2.87% on modules. The checker
now keeps names for function and constant arguments and checks paths
through calls. The counts do not isolate the cost of either operation.
I recommend tracking the reference corpus separately, since the larger
table corpus masks this change.
