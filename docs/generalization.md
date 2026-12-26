# What belongs to a definition?

Solve each definition before looking at its users. A missing parameter type
starts as a question with an identity, like a missing type argument. The same
parameter has the same identity everywhere in its body. Only generalize a
parameter if its uses leave its type open. If they constrain it, disagree, need a dynamic operation
(such as reading a field), or would give it a type containing itself, check
it again with the original gradual rule. A written `?` also settles a question,
including every question equal to it. An enclosing function's parameter belongs to that function.

Read the remaining questions from left to right in the type of an unannotated
definition. Give each a different name, starting at `a` and skipping names in
scope and those used in annotations inside the definition. Pass those names
through the same implicit quantification as in
`let id : a -> a = fun x -> x`. The type gets a hidden `poly` and the definition
gets a hidden `typfun`. A recursive call uses the enclosing type arguments.
A member of an unascribed module follows the same rule. A written signature
takes precedence. A tuple binding still matches its
right hand side once. Its names would need separate abstractions and a
different elaboration for projections, so they keep their previous types.

A use supplies its own type arguments. This can repeat a computation, even
one which builds a function. With no questions left there is no wrapper and
the computation runs once. The tests and probes are the original ones under
the wrapper. Count a test once, include unused tests, keep any failure and
collect samples across calls. Repeated calls can cost exponentially much
when each definition uses its predecessor twice.

A question which never reaches the type of a definition runs at `?`. Show
it by a free name in the inspector, using the same choice of names. A name
shown here makes no promise about a later edit.

## Examples and checks

See [the checks and measurements](generalization-checks.md) for the generated
programs, edits and performance comparison.

Today means before generalization, with unconstrained arguments defaulted
to `?`. The type is for the binding or
the expression of interest. Free letters in binding types mean implicit
quantification. An equals sign repeats the previous column of that kind.
Use the usual polymorphic identity, composition, pair, list functions and
Option. Until the library supplies them, write them in the program.
`use(f)` abbreviates `(f(1), f(true))`, and `i` abbreviates `fun x -> x`.

| # | Program | Type today | Type then | Value today | Value then |
|---|---|---|---|---|---|
|1|`let id = fun x -> x in (id(1), id(true))`|? → ?|a → a|(1,true)|=|
|2|`let id(x) = x in use(id)`|? → ?|a → a|(1,true)|=|
|3|`let id : a -> a = i in use(id)`|a → a|=|(1,true)|=|
|4|`let f = fun x -> x + 1 in f(3)`|? → Int|=|4|=|
|5|`fun x -> (x + 1, x && true)`|? → (Int,Bool)|=|function|=|
|6|`fun f -> (f(1), f(true))`|? → (?,?)|=|function|=|
|7|`fun x -> x(x)`|? → ?|=|function|=|
|8|`let f = fun x -> x.a`|? → ?|=|function|=|
|9|`let f(x) = 3 in use(f)`|? → Int|a → Int|(3,3)|=|
|10|`let f(x) = (x,x) in f(2)`|? → (?,?)|a → (a,a)|(2,2)|=|
|11|`let f(x) = fun y -> x in f(1)(true)`|? → ? → ?|a → b → a|1|=|
|12|`let f(x) = if true then x else f(x) in f(2)`|? → ?|a → a|2|=|
|13|`module M = { let f(x) = x } in use(M.f)`|? → ?|a → a|(1,true)|=|
|14|`let (f,g) = (i,i) in (f(1),g(true))`|? → ? each|=|(1,true)|=|
|15|`let both = compose(id,id) in use(both)`|? → ?|a → a|(1,true) once|(1,true) twice|
|16|`let both = compose@<?, ?, ?>(id,id) in use(both)`|? → ?|=|(1,true) once|=|
|17|`let both : ? -> ? = compose(id,id) in use(both)`|? → ?|=|(1,true) once|=|
|18|`let both = compose(id@<?>,id@<?>) in use(both)`|? → ?|=|(1,true) once|=|
|19|`let both = compose(id@<?>,id) in use(both)`|? → ?|=|(1,true) once|=|
|20|`let first3 = take(_, 3) in first3([1, 2, 3, 4])`|[?] → [?]|[a] → [a]|[1,2,3]|=|
|21|`let first3 = take(_, 3) in (first3([1, 2, 3, 4]), first3(["a"]))`|[?] → [?]|[a] → [a]|([1,2,3],["a"])|=|
|22|`let keep : ([a],Int) -> [a] = fun (l,n) -> l in let f = keep(_,3) in (f([1]),f(["a"]))`|[?] → [?]|[a] → [a]|([1],["a"])|=|
|23|`let n = None`|Option(a)|=|None|=|
|24|`let ns = [None, None]`|[Option(?)]|[Option(a)]|[None,None]|=|
|25|`length([None, None])` (list)|[Option(?)]|[Option(a)]|2|=|
|26|`typfun a -> length([None,None])` (list)|[Option(?)]|[Option(b)]|type function|=|
|27|`Some(3)`|Option(Int)|=|Some(3)|=|
|28|`let n : Option(?) = None`|Option(?)|=|None|=|
|29|`let f = fun (x : ?) -> x in use(f)`|? → ?|=|(1,true)|=|
|30|`let f : ? -> ? = i in use(f)`|? → ?|=|(1,true)|=|
|31|`let f = if true then i else i in use(f)`|? → ?|a → a|(1,true)|=|
|32|`let x = id(3) in x+x`|Int|=|6 once|=|
|33|`let f = (test true end; i) in use(f)`|? → ?|a → a|one pass|=|
|34|`let f = (test false end; i) in 0`|? → ?|a → a|one failure|one unfinished test|
|35|`let f(x) = (test x == 1 end; x) in (f(1), f(2))`|? → ?|=|one failure|=|
|36|`let f = (1; i) in use(f)` (probe 1)|? → ?|a → a|one sample|two samples|
|37|`let f = i in let a1 = pair(f,f) in let a2 = pair(a1,a1) in 0`|Int|=|0|=|
|38|`let outer(x) = let y = x in y in use(outer)`|? → ?|a → a|(1,true)|=|
|39|`let f = i in let g = i in g(1)` (edit 1 to 2)|? → ?|a → a|2|=|
|40|`let f1 = i in … let f1000 = i in f1(1)`|? → ?|a → a|1|=|

The compatibility check matters even when a type looks better. For example
`let f(x) = x + 1 in if true then 0 else f(false)` returns 0 today.
Checking every caller against a stricter domain would reject it. Even a
successful call can sharpen a result too far. In `if true then 0 else id(false)`
the branches would disagree. If a walk with inferred instances introduces
a mark, retry that definition with their arguments set to `?`.

In example 19, `id@<?>` supplies a dynamic domain and range. Composition
makes the other identity's domain equal to that range, and its result is
the same type again. All three arguments are settled, so there is only one
computation. In example 34 the unused body has no result yet. Its site is
counted once as unfinished, as for a written type function.

## Repeated computation

Here is the depth-four measurement. The pair function takes both arguments
but returns just one, so building a larger result cannot account for the cost.

```
let pair : (a -> a, a -> a) -> a -> a = fun (x,y) -> x in
let f(x) = x in
let a1 = pair(f,f) in
let a2 = pair(a1,a1) in
let a3 = pair(a2,a2) in
let a4 = pair(a3,a3) in a4(1)
```

Replacing each line by `let a2(x) = a1(a1(x)) in` and so on measures
nested functions. For a growing pair, use
`let pair : (a,a) -> (a,a) = fun (x,y) -> (x,y) in` and end with
`let _ = a4 in 1`. The evaluator work counter gives these steps.

| Depth | Growing pair | Fixed result | Nested | Replay of unchanged root |
|---|---:|---:|---:|---:|
|1|316|296|260|0|
|4|2,719|2,223|1,837|0|
|8|42,443|33,787|27,401|0|
|10|unmeasured|134,457|108,871|0|

The incremental cache reads the previous run. It cannot share the two calls
in this run. At depth 20 the tree has 1,048,576 leaves. Erasing type
applications in general would change casts, test reports and probe samples.
I would first try a per-run table for closed computations without tests or
probes, keyed by the closure including its environment and the actual type
arguments. A hit must preserve the work limit. This would share the pair
computation. The nested case also needs sharing of ordinary calls.

## Changes after the independent reading

The comparison starts at `e40b421059`, with both requested inference fixes.
The later merge of `844e51d723` includes the final tuple matcher. A missing
argument with no evidence still runs at `?`.

The solver now compares the marked sites with those in the previous walk,
when the types were still open. It already has both maps. An unbound name
marked at the same place in both cannot by itself cause a retry. This also
covers patterns, labels and transparent projectors. A retry at a written
scheme looks for a marked result that was required to be polymorphic anywhere
in the definition. The solver keeps the outer abstraction only if it
removes a mark and introduces none. Retrying every error had hidden arity and naming
errors on written type functions. Seven existing quantification tests
caught that mistake.

| Program or part | Before | Now | Observation |
|---|---|---|---|
| `let a = (id(1), oops)` | `?` at the call | `Int` | the name still has its error |
| `fun (x, _) -> x` | `(?, ?) -> ?` | `(a, b) -> a` | `f@<Int,Bool>(1,true)` gives 1 |
| `fun ((x,y),z) -> x` | `((?, ?), ?) -> ?` | `((a, b), c) -> a` | `f@<Int,Bool,Int>((1,true),3)` gives 1 |
| `rep` below | `? -> Int -> [?]` | `a -> Int -> [a]` | `rep@<Int>(1)(2)` gives `[1,1]` |
| `let e = nil()`, with `nil : () -> [a]` | `[a]` | `[a]` | `e@<Int>` already worked |
| `let e = []` | `[?]` | `[?]` | no missing type argument or parameter |
| `id` in `module M : { let n : Int } = { let id(x) = x; let n = id(1) }` | `? -> ?` | `a -> a` | usable at both Bool and Int inside M |
| `let h : a -> a = if true then compose(id,id) else id` | marked | `a -> a` | `(h(1),h(true))` gives `(1,true)` |
| `let h : a -> a = (let u = 1 in compose(id,id))` | marked | `a -> a` | the same pair |

For `let rep = fun x -> fun (n : Int) -> if n == 0 then [] else x :: rep(x)(n - 1)`,
the recursive result in the probe is still being synthesized. Its marker
`SynSwitch` used to count as positive evidence for `?` against the list
expected by `::`. No such result supplies evidence now. Tuple patterns
use the same recursive parameter rule at every depth. A wildcard has its
own site. A module item uses the existing signature expectation for its
pattern. A hole in a signature or an unfinished type declaration can hide
later members, so in that case the check still defers to the signature.

## What remains open

Both questions below have tests of the present behavior. Each is also
drawn alongside the main random program and checked independently.

* **2a.** With `let pick = fun (x,y) -> if true then y else x` and
  `let d : ? = true`, the known argument in `pick(1,d)` chooses Int.
  The result is a failed cast of true to Int. Using that result as a
  condition now gives a mark where the original program returned "yes".
  I would let a dynamic argument to a repeated inferred variable keep
  the instance dynamic. Written schemes could keep their current rule.
* **2b.** With `module M = { let id(x) = x }`, checking
  `module N : { let id : Int -> Int } = M` gives a mark. `N.id(1)` still
  gives 1. I would specialize members at the signature boundary, with
  one evaluation of M and the usual type application per member.

## Measuring the repairs

The slow timing test takes five samples and prints the median in milliseconds.
It prepares syntax and edits before timing, gives cold programs fresh ids and
keeps the ids for a literal edit in the middle. For the loop it times evaluation
of an already elaborated program. The work counter alone cannot see syntax
traversals. These are local measurements on a shared four-core host.

| Work | Before | After |
|---|---:|---:|
| 100 definitions cold / edited | 122 / 28 | 139 / 46 |
| Same after `type T = Int in` | 103 / 116 | 145 / 58 |
| Seven nested functions and `oops` | 1,344 | 47 |
| 100 closures over a body with 60 pairs | 126 | 17 |

I ran both revisions together, one process each. In an earlier pair just
before the label fix, the two cold checks also took longer or stayed
close, and the edit without a type rose from 25 to 36 ms. The edited
check with a type fell from 79 to 37 ms. The cache now does extra work
on a hit to discover and check the names a body reads. The comparisons
also include the upstream merges. I have not isolated how much time is
due to each change. The 1,000-definition check retained 999 bodies.
The repeated computation step counts above were unchanged.

The test map still groups reports by site, with no invented report for
an unused test. Its search for sites now remembers the result under the
body itself in a weak map. Repeated closures share it. An edited body with
the same id cannot reuse it. A body without tests contributes nothing.
This also works when running without statics.

The definition cache now uses the lookups in #3609's
`DefinitionInputs`, following types and module paths and recording missing
names too. It needs a written type and constructor walk beyond the free
variables read by the argument solver. It compares float bits with the
same walk as the whole-program cache. Fresh binder names depend on which
type names are occupied. The retained definition uses the same context
replacement as a recursive probe. #3609's `DefinitionWalk` should replace
this temporary cache. That branch was read separately.

I counted evaluator transitions with generalization on and off in the same
`perf_incr` harness, for the edit of 0.55 to 1.55 in `colors.hz`. The extra
work is exactly 23 trampoline steps per type application.

| Work | Cold | Edited |
|---|---:|---:|
| Steps before | 107,088 | 22,358 |
| Steps now | 114,540 | 24,221 |
| New type applications of `at` and `wash`, each | 152 | 38 |
| Of `on_code` and `probe_text`, respectively | 4 and 16 | 1 and 4 |
| Total new type applications | 324 | 81 |
| Extra steps | 7,452 | 1,863 |
| Ordinary application expressions, both runs | 1,596 | 330 |
| Function calls, both runs | 508 | 125 |
| Ascriptions, both runs | 1,080 | 243 |

There was no doubled cast or ordinary call to remove. The temporary
transition counters were taken out after the comparison.

## What the laws compare

The real merge of `4b13b786ec` brings in `Programs.gen`. In the conflicts
I kept the newer pattern holes and the distinction between modules and
labelled tuples. Where the generator needs a tuple made from members, it
projects them. The existing generator of polymorphic programs also draws
an inferred identity, branches and local bindings.

For the compatibility law, the same parsed program goes through statics
twice. The reference run disables generalization of bare bindings, including
module members. This isolates this change from the inference repairs and
other changes on both branches. The comparison checks marks and uses the
evaluator law's observation of data and call results. It does not compare
the bodies of returned closures. Seed 42 showed why that matters. A
specialized closure carried an extra parameter ascription. Other generated
cases call the definitions, write their inferred type down and compare
after changing ids, order or one definition.

With seed 42 at `e40b421059`, the focused examples failed for independent
marks, wildcard and nested parameters, recursion, the member missing
from a signature, both written computations and reuse after a type.
The nil example passed there. A stronger assertion at `92a0b033b9` found
that the inner definition of `fun x -> let inner = fun y -> (y,true + 1)
in inner(x)` still lost its type. A type-only walk can skip operands. Now
even if an error appears for the first time during a full walk, the retry
must remove a mark without adding one for its answer to win.

### Integration

The coordinator requested the constructor branch after the full quick
run. I merged `b146d84876` with `844e51d723` already in the history. The
constructor merge actually has `1ff82d4a90` as its second parent. I kept
the later argument comparison in the shared meet and added the constructor
branch's label evidence there. Applications now share
`MatchedTyp.instantiate_polys`.

A bare `None` as an entire definition keeps its declared scheme, even
inside parentheses. For a partial instance such as `Good(3)` the inspector
names the missing argument in `Int -> Res(a, Int)`. The original definition
site still determines scope. Using its unwrapped site for scope lost
generalization under parentheses, which the existing probe and test cases
caught. In a probe of a join, an empty list and a pending recursive result
give no evidence. They differ from a sibling whose actual value has
type `?`. Before reporting a conflict the solver lets a waiting inner
call contribute the known part of its answer. The diagnostic test in
`2c9afc0154` needs the first component of `id(((1,None),1))` to locate
the mistake at the Bool in the opposite branch.

The single full quick run at `29bd8f4d45` reported 11,651 cases, 7 skips
and four failures. The 65 Generalization cases took 0.99 CPU seconds,
at most 0.14 each. The generator branch brought in tests for three gaps.
A reference in a nested signature must print by its declaration's name,
the inspector at a duplicate module name must present the marked signature
item, and a redundant cast must keep the closure itself. I fixed those
in the printer, cursor and cast rule. The fourth was a law about variable
uses. It still checks each context against its binder and now checks the
instance at the elaborated type arguments. The four suites passed on
rerun at seed 42, 201 cases.

The broader rerun after the merge passed 2,374 affected cases. Full
seeds 1 and 42 then found the same smaller regression. With
`let id(x) = x in id((?=7,known=(None,8))).known`, a cast to an
unfinished label blocked a projection that used to return `(None,8)`.
The solver already avoids inventing such casts at fully determined
arguments. It now applies that same check to a partially determined
type before naming its open parts. The short generator now always exercises an
unfinished label with an open constructor argument.

The reader's 2c, projecting a named field after assigning labels to the
result of an unlabelled pair, was already stuck in the comparison.
It is different from this successful projection of an existing field.

All three laws passed at seeds 1, 7, 42 and 101 on `8384b8cc73`.
Per seed the full runs cover 100 accepted programs from the main
generator, 24 edits to a type and 100 comparisons with a definition's
type written down. The final focused run passed all 171 cases. Its 65
Generalization checks took 1.60 CPU seconds in total, at most 0.183 each.

### Scaling with an error

The benchmark doubles from one level to eight. The original failure grew
about threefold for every additional level. With the retry fixed, the
first scaling run still failed the default linear budget. Profiling showed
the repeated probes, context repair and expression walks. I added this
family to the existing quadratic groups for statics and edits. In a
separate stress run at depth 32 the fit for statics rose to 2.53, with
54.5 million counted operations. Deep nesting still needs work. The CI
family stops at eight to bound runtime, and catches the original regression
well before that. No existing family's allowance changed.

The evaluation profile also showed repeated expression walks. At each
type application `DHExp.ty_subst_many` specializes the remaining body.
It makes fresh objects, so a weak key alone on those objects cannot
reuse a search in the original. The evaluator now gets that body from
the existing `EvalInfo` entry where possible. The first search populates
the entries for nested abstractions too. At depth eight, evaluation fell
from 176,284 to 150,209 operations. Substitution still visits those
bodies, so I recorded quadratic limits for both evaluation stages of
this new family. A nested test now checks sharing with its enclosing
abstraction. All 330 focused cases passed after this change.

| Stage | Fitted exponent | Limit |
|---|---:|---:|
| Parse | 0.99 | 1.45 |
| Make term | 1.31 | 1.45 |
| Check | 2.05 | 2.45 |
| Syntax | 1.13 | 1.45 |
| Evaluate | 1.63 | 2.45 |
| Edit | 1.92 | 2.45 |
| Evaluate after edit | 1.63 | 2.45 |

The generator merge brought in a self-test that deliberately supplies
four stale results. I updated one expected line for the current printer's
parentheses around a hole. It still detects all four stale results.

The last evaluator change, `d14051c57b`, passed formatting, the release
check and `make ci-test-perf` with 26 budget tests and 42 scaling
families. The paired timing table above is for `8384b8cc73`. On the
last code commit the same medians in isolation were 135 / 55 ms,
130 / 66 ms after a type, 46 ms nested and 14 ms for the loop.
The 1,000-definition and repeated-use tests passed again.
All four law runs passed again on that commit, including seeds 1 and 42.
I ran the full quick suite once, then reran affected suites for the
repairs and the late merge.

## Comparison with the merge base

`bench/perf-compare.sh` compared `7ef5811721` with `d14051c57b`. I
substituted the trash command for the script's cleanup commands during
the run. The incremental harness used the base's own version on that side
because it lacks the new labelled argument `~ctx`. Other stages used
the same harness. All measurements completed. The report's significant
rows follow, with medians for times.

| Measurement | Base | Branch | Change |
|---|---:|---:|---:|
| let100/edit calls | 1,636,026 | 2,161,877 | +32.1% |
| let500/edit calls | 8,712,613 | 11,603,106 | +33.2% |
| modules.hz steps | 1,807 | 1,505 | −16.7% |
| colors.hz steps | 107,510 | 114,962 | +6.9% |
| tuples.hz steps | 7,510 | 7,737 | +3.0% |
| colors.hz steps after edit | 22,394 | 24,257 | +8.3% |
| let100/cold/syntax ms | 3.65 | 21.3 | +484.7% |
| let500/cold/syntax ms | 15.7 | 83.5 | +430.5% |
| let500/edit/syntax ms | 25.3 | 68.6 | +171.3% |
| rich/cold/syntax ms | 1.41 | 4.28 | +202.5% |

Total evaluator steps rose 0.2%, from 3,520,873 to 3,528,434. The colors
edit reused 1,985 nodes, up from 1,940. Both step differences for colors
match the isolated type application experiment exactly.

The editor slowdown is substantial. The fitted growth budgets do not
detect a larger fixed cost per binding. These chains bind integers using
`x0 = 0`, `x1 = x0 + 1` and so on. No generalized functions run here.
The calls cover both statics and syntax. The syntax timer starts after
statics returns and includes term construction and measurement. I checked
that `CachedSyntax` itself is unchanged. Both `MakeTerm` and `Segment`
differ across this merge base, including changes from the generator
merge. I did not isolate the cost to a particular change. I would profile
the term and measurement parts of that pass separately before changing
either cache.
