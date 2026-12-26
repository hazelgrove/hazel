# Checking generalization before the independent reading

For the later repairs and measurements, see the [updated results](generalization.md#changes-after-the-independent-reading).

The [design and examples](generalization.md) describe the change from the
inference baseline. These checks used a four-core, 6 GB build slot.

## Results and limits

The solver already groups equal questions. It now keeps the representative
of a group with no answer, including groups inside a partly solved type.
The existing implicit quantification pass takes the groups that escape a
definition and inserts the same abstraction as for a free name in an
annotation. The cursor reads the previous walk's expression info for the
remaining groups. Both use the same name supply. A written type name in
an inner definition must remain free there, even if the outer definition
also needs a name.

In `let id(x) = x in id((?=7, known=3)).known` the answer is 3. Inferring
a cast to the unfinished tuple type blocked the projection in the first
implementation. Seed 7 caught this in the law comparing against a gradual
binding. A type argument that would require such a cast now defaults to
`?`. Inference and casts share the test for unfinished labels in `Typ`.
When substituting for an inferred parameter in an unlabeled tuple, a
dynamic argument keeps the label open as it was before generalization.

The existing test map groups executions by site. Neither written nor
inferred type functions originally reported an unused test in this checkout.
When evaluation reaches a type abstraction, a walk over its body now records
the test sites with no executions. They count as unfinished until there is a
result. The walk skips types. It costs a traversal because the evaluator also
runs without statics and an unused body never produces an evaluation event.
The existing probe mechanism already retains samples of all executions.

The `Generalization` suite adds 48 quick checks, 1.97 s in total at seed 42.
The slowest took 0.47 s. The full law ran 100 cases at each of seeds 1, 7,
42 and 101. It compares with a gradual definition, writes back the shown
type, changes ids and order, and compares edited and fresh evaluation.
The generator draws both edits of a definition and edits of a use. A
generated empty case exposed reuse under a shared invalid id at seeds 7,
42 and 101. The syntax and evaluation caches now exclude that id. Rechecking
a generalized expression uses the actual elaborated abstraction whose type
is recorded on the surface term. The evaluator's program-entry law caught
a name change that also needed recording on the inner function.

A separate comparison used `Programs.gen` at size 3 on `40d71c2dee` and
this branch. It observed data and results of calls, treating closure bodies
as opaque and dropping redundant casts of quoted terms to their own sort.

| Seed | Accepted by base out of 100 | Newly rejected | Different observations before the label fix |
|---|---:|---:|---:|
| 1 | 98 | 0 | 0 |
| 7 | 99 | 0 | 3 |
| 42 | 97 | 0 | 1 |
| 101 | 99 | 0 | 1 |

Replaying the five differences after the fix gave four exact matches.
In seed 7, program 2, the base printed an abbreviation error in quoted
code. Here the code reads `9 + 1 + 0`. A cast to the quote's own sort
now succeeds. This comparison cannot establish equivalence for arbitrary
functions or programs. The full quick run was interrupted at a nested
recursion case. The remaining suites ran separately and the failing suites
were rerun after repair.

## Work and timing

The checker reuses a binding's info and elaboration under the same checking
inputs, adapting contexts with the recursive probe's existing operation.
It can miss on a changed context, a changed ancestor, an active solver
or a probe. The 1,000-definition test puts twenty chains of fifty functions
in one program. After changing one literal, 999 bodies retained their
original elaborations. It took 4.13 s including construction and both checks.
A single 1,000-deep editor paste did not complete. The separate editor
scaling test measures chains from 4 to 64. In the twelve-level recursive
test, discarded walks now skip operands that cannot contribute facts.
The first run was interrupted after five minutes at that test. Statics now
takes 0.1 s there.

All 26 performance budget tests passed. The cold evaluation took 96,438
steps against a budget of 106,000. The edit took 270 against 300. All 41
scaling families passed. A separate run of the new family measured
`n^1.02` for statics and `n^1.00` for editing, with a limit of `n^1.45` for
each.

The performance comparison used the merge base with `origin/dev`,
`6384e08263`, before the final label fix. That base also predates the
inference work. Both revisions ran the same 75 programs. Total cold steps
rose from 3,533,017 to 3,539,934, up 0.2%. The table includes every change
of at least 1% and 20 steps.

| Program | Base steps | Branch steps | Change |
|---|---:|---:|---:|
| module-signatures.hz | 3,176 | 2,386 | −24.9% |
| modules.hz | 1,807 | 1,505 | −16.7% |
| polymorphism.hz | 8,503 | 9,420 | +10.8% |
| colors.hz | 107,892 | 114,540 | +6.2% |
| tuples.hz | 7,405 | 7,737 | +4.5% |
| adts.hz | 4,881 | 4,792 | −1.8% |
| errors-malformed-tables.hz | 1,214 | 1,194 | −1.6% |
| table-api-missing-values-fillna.hz | 7,445 | 7,533 | +1.2% |
| colors.hz after an edit | 22,559 | 24,221 | +7.4% |

The colors edit reused 1,973 nodes, up from 1,928. Its extra work calls
for profiling repeated type applications. None of the editor call counts
changed by 5%. Timings below changed by over 1 ms and 10%, with no overlap
in five rounds. The paste action runs with empty statics before term
construction. These measurements do not isolate a cause for its slowdown.

| Benchmark | Base ms | Branch ms | Change |
|---|---:|---:|---:|
| let100/edit/syntax | 18.8 | 11.9 | −36.9% |
| paste/list64/paste | 4.76 | 8.21 | +72.7% |
| paste/tuple64/paste | 3.17 | 6.57 | +106.8% |
| paste/list256/paste | 10.5 | 27.7 | +164.7% |

## Decisions to review

* A tuple binding still destructures once. Generalizing the names separately
  would need a rule for distributing the abstraction over projections.
* A recursive use takes the enclosing instance. A bare inferred name denotes
  an instance, while the binding shows its scheme. Should the context
  inspector also show that instance inside the definition?
* An unused test is counted as unfinished. Running it to obtain a verdict
  would require choosing arguments for a body the program never called.
* The [repeated computation measurements](generalization.md#repeated-computation)
  motivate a per-run cache. Sharing must account for the environment, casts,
  tests, probes and evaluation limits. This branch keeps the existing cache.
