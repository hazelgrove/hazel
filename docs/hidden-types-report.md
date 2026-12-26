# Hidden types

Branch `cut/7-hidden-types` starts at `6e610fea09`. I merged the design table
in `0bce5e0a84` and pushed the [plan](hidden-types-plan.md) in `051a0c7bac`.
I opened no pull requests.

All 40 examples and all 12 design choices give their requested first answers.
I kept every expectation in the supplied table. I added seven examples, including
two views sharing `Db.T`, two independent seals, and sets made with different
orders after their maker has gone out of scope. The suite also compares
steps and checks evaluation of a value with a scope error.

## Suggested pull requests

| Title | Commits | Description |
| --- | --- | --- |
| Allow type declarations without a definition in signatures | `dd52f40041` | Read, edit and print both forms of type member. Keep the parameters of a declaration such as `type T(a)`. |
| Give each selected hidden type an owner | `cc7f0e0ff1` | Keep a reference bound within its signature and compare selections using the names of their modules. |
| Check implementations and publish their signatures | `60ae4b4569` | Check values using the implementation's definitions. Publish the interface, including shared types in parameterized views. |
| Explain where a hidden type loses its name | `f859d49c7f` | Report unnamed projections, escaping types, unsupported dependencies and equality. Test separate views and different orders. |
| Evaluate modules with hidden types | `067494ba23` | Keep private checks on casts, including failed casts. Project plain values. Run the whole table, the stepper comparison and a probe. Check exact membership at direct arguments. |
| Generate equivalent module programs | `4c62068701` | Exercise the four laws with different implementations and different names. Follow a projected alias to its original module. |
| Teach hidden types in the editor and reference | `e704369eab` | Show the declaration in the inspector. Complete it through its owner. Add examples and a reference slide. |
| Check the arity and order of hidden declarations | `b0153bca45` | Check each hidden member's kind, and defer checking a value when its representation is defined later. |
| Preserve aliases through module members | `67c7e342be` | Record which module each binding exports while its local names are in scope. Check two members naming the same local module. |

`ed5cdb9f77` applies the formatter across the steps. The slide count fix in
`dad81454db` belongs with the editor and reference changes. I recommend
keeping the arity and alias fixes with the checker if these are split.

## Decisions

* I used the first answer wherever the table gives two. A function cannot yet
  return its module parameter's private type or require that type in another
  parameter. Calls in paths and refinements after signatures remain future work.
* I recommend exact membership for a direct argument, including a literal.
  An explicit signature remains the way to drop helpers. This changes older
  examples and the module fault generator. A missing member gets priority over
  an extra member at the same argument.
* I recommend displaying a projected hidden value plainly and showing
  `type T = ?` when inspecting a whole evaluated module. A failed private cast
  shows the name `T`. These are display choices. The checker retains the
  selected type.
* A module annotation seals again. I recommend using a type parameter for
  two views that need to share a type, or writing `type T = Db.T` when the
  views should also export the type. The checker suggests both for separate
  seals of a common source.

## Where the work lives

The signature grammar and `Sig.member` use optional definitions. This
replaced `TypeManifest` and the tests that treated a missing definition as a
hole. I removed the future-change flags in the older module suite. Actual holes still have
their own examples.

I adapted the ideas of opening hidden declarations with their definitions,
naming projections and erasing paths for execution from `tyvars`. There is no
new definition pass. In this tree `Typ.bind_sig_item` serves both naming and
type declaration processing. An unnamed projection keeps the reference and
gets an error at selection.

The existing resolution of sibling references carries a hidden member until
a module path or a definition is available. `Typ.same_hidden` asks the
existing naming operation for the paths' names. The context records aliases
and, separately, which module a view sealed for diagnostic advice. A seal's
origin plays no part in equality.

`Statics.binding_item` needed changes for checking against local definitions
and remembering exported modules. This is the place to check when merging
the parallel repair. It already looks up the entries for sibling references.
I reused them in `InfoMod.exported_modules`. This removes the need for a second
walk over the definitions and their patterns in `ModuleNames`.
I left `ModuleHelpers.exported_type` alone.

`Typ.leave_scope` already knows which binders end and whether an alias
survives. It calls back to one place in statics for the diagnostic. The
program's result is exempt. Equality uses the existing walk looking for
functions in comparable types. The editor uses the same marks, type
information and completion labels as the checker.

The evaluator uses the existing embedded-type boundary and the existing
module cast. The declaration stays in the cast long enough to check the
actual representation. Casts keep their private names when combined. `Typ.erase_hidden`
runs at `StaticsBase.embedded_typ`. The existing cast looks up the real type
members and substitutes the evidence with `Typ.map_member_refs`. The stepper
and probes use that same evaluator.

## Faults the laws found

At seed 42 I tried each of these changes separately, using the quick
counts. Each corresponding law failed. I removed all four changes.

| Law | Deliberate fault |
| --- | --- |
| Changing the representation preserves errors outside | Publish the original implementation type after checking the signature. |
| A hole-free, accepted module use has no unknown in its type | Apply runtime erasure to projected types in the checker. |
| Showing the definition preserves acceptance and value | Replace a hidden value with a hole during the module cast. |
| Replacing an alias preserves type and value | Ignore `stands_for` when following a module name. |

Seed 42 also found an actual fault. After `module P = { module Inner = m }`
and `let b = P.Inner`, a use of `b.x` at `m.T` failed. The old generator
drew direct aliases. The shared generator now draws projected names too.
An arity experiment on `e704369eab` accepted `type T = Int` for `type T(a)`
and accepted `let x = true` before `type T = Int` under a signature requiring
`x : T`. The additional laws vary the number and order of declarations.

The other alias fault appeared when a sealed module and a second name for
it were exported as siblings. Before `67c7e342be`, `P.I.read(P.J.start)`
could fail even with `module J = I`. The generator now draws siblings as
well. The exact location and text of a diagnostic and the inspector's
wording are examples in the suites. Equivalence of two generated programs
does not specify where a message belongs or what the reader sees.

## Checks

Each of the six laws passed its full 100 draws at seeds 42, 325, 3451,
3455, 3555, 3556, 7 and 11858. The first four also run two draws apiece
in quick tests, the other two six apiece. All runs used the Node runner.
I ran the focused module, naming, type, elaboration, editor and evaluation
checks during development. The new slide passed the slow reparse check.
The CLI found no errors on it and evaluated it to `(2, 0)`.

Formatting, `dune build @check`, `make ci-check`, the quick script checks
and `make ci-test-perf` passed. The evaluator took 96,438 steps cold and
270 after an edit, within budgets of 106,000 and 300. Scaling passed.

I used the four cores and 6 GB available here. I built the test program
separately and ran the quick suite once in two parallel Node shards.
Of 11,069 tests, only the expected error count for the signature slide
failed. Example 29 now intentionally rejects an extra member at a direct
argument. I corrected the count from 12 to 13 in `dad81454db` and ran
both the reference and full documentation error tests. Both passed.

The 86 new quick cases took 2.34 CPU seconds together, including 0.95 for
the design suite and 0.25 for the laws. The longest new case took 0.27.
These figures count the new named cases. They do not isolate the extra
examples in existing tests such as the inspector or reference slides.
The existing reference error check took 2.92 seconds for all slides.
I did not rerun the entire quick suite, run all unrelated slow tests or
try the editor in a browser.

## Documentation timings

I compared release builds at `6e610fea09` and `dad81454db` on identical
input, the 73 documentation programs present at the start. The new slide
has no counterpart there. Checking includes elaboration. Parsing, making
the term and preparing evaluation information are outside the timers.
Evaluation uses the work counter with the benchmark's 20 million step limit.
Every program finished. The extra diagnostic was example 29.

The numbers are CPU milliseconds. I ran four pairs of Node processes,
one per version, with one warmup and five timed passes per process. For
each run I summed the per-program medians. The table gives the median
of the four sums for each column, so the rows need not add up exactly.

| Input | Checker before | Checker after | Evaluator before | Evaluator after |
| --- | ---: | ---: | ---: | ---: |
| 11 reference slides | 389.49 | 383.14 | 140.87 | 150.99 |
| 62 table programs | 719.98 | 752.77 | 685.10 | 695.75 |
| All 73 | 1109.47 | 1135.91 | 831.35 | 846.74 |

Evaluation was slower overall in each pair, by 1.4% to 16.2% with a
median paired change of +2.1%. The checker varied from −0.7% to +5.7%,
with a median paired change of +2.6%. There were exactly 1,316,384
evaluation steps on each side. The timings include the cost of a step.

I followed up using the benchmark's V8 precise coverage method, counting
calls during the two stages separately. On ADTs, tables, polymorphism,
module signatures, modules and left join, the checker made 0.5% to 2.6%
more calls, most on the two module slides. Evaluation call counts changed
by under 0.7% on five. They fell by 6.7% on module signatures, whose
argument error changed. The checker now checks for hidden paths at the
embedding boundary and records exported module names. The measurements
do not isolate either cost or explain the whole timing change.

## Comparison with dev

I ran `bench/perf-compare.sh $(git merge-base HEAD origin/dev)` once.
This covers the earlier branches too. The base was `703df124a2` and
the head was `dad81454db`. I temporarily changed the launcher to schedule
the two measurements in parallel and use `steve trash` for cleanup.
That accounts for the report's `-dirty` label. The measured sources,
benchmark programs, sample counts and thresholds were unchanged. I restored
the launcher. The machine trash directory was read-only, so I used the
job's temporary directory as the trash root for the temporary checkouts.

These were all six significant changes, in evaluator steps. The total
for 76 programs fell from 3,534,941 to 3,531,117. A base that predates
the module language reads the new examples differently, so these numbers
cannot establish a speedup for hidden types.

| Program under `hazel-programs/docs` | Base | Head | Change |
| --- | ---: | ---: | ---: |
| `reference/hidden-types.hz` | 1,568 | 818 | −47.8% |
| `reference/module-signatures.hz` | 3,176 | 2,401 | −24.4% |
| `b2t2/errors-using-tables-midfinal.hz` | 1,539 | 1,217 | −20.9% |
| `reference/modules.hz` | 1,807 | 1,505 | −16.7% |
| `reference/adts.hz` | 4,881 | 4,792 | −1.8% |
| `b2t2/errors-malformed-tables.hz` | 1,214 | 1,194 | −1.6% |

There were no significant changes in editor calls, timings or incremental
work by the report's thresholds. The incremental comparison used the base's
own harness because that version of the evaluator cache lacks `reused`.
Its one timing round and the differing harnesses limit that comparison.

Checking after an edit rose from 19.6 to 25.8 ms for 100 bindings and
95.1 to 124.5 ms for 500. The timing ranges overlap, but the medians
rose by about 31% in both cases. Editor calls rose 1.4% and 1.2%.

To separate earlier changes I ran the same `let` benchmarks on the merge
base, `6e610fea09` and this branch in parallel. The table gives medians
of five rounds of three repetitions in ms, and a separate V8 call count.

| Edit | Merge base | Starting point | Hidden types |
| --- | ---: | ---: | ---: |
| 100 bindings, statics | 16.9 | 21.5 | 21.0 |
| 500 bindings, statics | 88.2 | 102.0 | 110.3 |
| 100 bindings, editor calls | 2,263,185 | 2,293,341 | 2,293,841 |
| 500 bindings, editor calls | 12,148,911 | 12,296,313 | 12,298,830 |

Most of the increase in calls was present at the starting point.
For 500 bindings the extra 8.3 ms over that point deserves watching.
The ranges were 99.3–156.8 and 104.1–155.0 ms. I could not establish a
repeatable cause from these timings. I recommend keeping this comparison
when merging the module branches. I changed no performance budgets.
