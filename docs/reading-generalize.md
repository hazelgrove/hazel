# Reading `try/generalize-definitions`

An independent reading of `bb4b815a68`. No code was changed. Every type, value
and time below comes from a run. "Base" is `77e88594f1`, "head" is
`bb4b815a68`. I also built `0a10a117a9` (inference-gaps merged, before
generalization) to tell the two parts apart. On the
112 programs that I ran on it, it gives what the base gives, so what follows
belongs to generalization itself.

Checking and evaluation times are medians of five runs in a development build,
to be read as ratios. The paste times in section 4 are from release builds.

**In short.** The central idea works and the ordinary cases are right. Three
things should be repaired before a merge: a mistake inside nested functions
makes checking exponential (1), some accepted programs are now rejected or get
a failed cast (2), and evaluation walks a function's body each time the
function is made (3).

## The branch is not on top of `77e88594f1`

It forks from `40d71c2dee`. Six commits of `try/hole-inference-2` are missing
(`3123bda52a` to `77e88594f1`), so `git diff 77e88594f1 bb4b815a68` shows
`fits_all` and `TupleEntry.paths` as removed. Nobody removed them. The merge
has no conflict. I built it: the quick suite passes, and 112 of my programs
give the same types, errors and values as the head.

## Findings, the most serious first

### 1. One mistake inside nested functions makes checking exponential

    let f0 = fun x0 -> let f1 = fun x1 -> let f2 = fun x2 -> … (x5, 5) …
      in f2(x1) in f1(x0) in f0(true)

Replace the innermost `5` by an unbound name, as happens at almost every key
while a name is typed. Checking after that edit, in ms:

| Nested functions | 2 | 3 | 4 | 5 | 6 | 7 |
|---|---:|---:|---:|---:|---:|---:|
| Base | 2.2 | 2.6 | 2.3 | 4.1 | 2.9 | 3.3 |
| Head, mistake | 8.5 | 14.8 | 36.2 | 94.5 | 263 | 803 |
| Head, other literal | | | | | 11.3 | |

A cold check at depth 10 took 19.8 s, against 4 ms. The factor is about 2.9 a
level. An ordinary shape is enough:

    let outer = fun xs -> let go = fun acc -> let step = fun x ->
      let pair = fun y -> (x, y) in let tag = fun z -> (z, 5) in
      (pair(acc), tag(x)) in step(acc) in go(xs) in outer(true)

goes from 2.3 to 59.7 ms.

From the code: a definition is walked with an open parameter, then with the
names, and when that walk has a mark, again from the start with
`go(false, 1, nothing_known)` in `Inference.solve_anew`. Each walk gives the
definitions inside another context, so `solved` and `walked` miss. That makes
three walks a level. With `(x : ?)` as parameters it stays linear. The scaling
families have no program with an error, so no budget sees this.

### 2. Accepted before, and now rejected or stuck

**a. A known type beside a `?`.**

    let pick = fun (x, y) -> if true then y else x in
    let d : ? = true in
    let r = pick(1, d) in if r then "yes" else "no"

Base: accepted, `"yes"`. Head: `pick : (a, a) -> a`, `r : Int`, the error
"Expecting type Bool but got inconsistent type Int", and the value is stuck at
`if true:Int:Bool`. `pick(1, d)` alone has no error, but its value is the
failed cast `true:Int` where it was `true`. `[x, y]` gives `[1, true:Int]`.
A written `(a, a) -> a` does the same, but here the user wrote nothing. The
retry with `?` only sees marks, and only in the definition that has the use.
Here no mark is in `r`, so it does not help.

**b. A module with an inferred polymorphic member, as a value.**

    module M = { let id = fun x -> x } in
    module N : { let id : Int -> Int } = M in N.id(1)

"Expecting type { let id:Int -> Int } but got inconsistent type
{ let id:poly a -> a -> a }". Base: accepted. The same happens for

- a function that takes `{ let id : Int -> Int; let n : Int }`, applied to `M`,
- the signature `{ let id : ? -> ? }`: a `?` at the user's side is no way out,
- `if true then M else N` and `[M, N]`, where `N.f : Int -> Int`.

The value is still right in each. A `?` on the member in `M` helps. A
polymorphic value is instantiated where it stands alone, not inside a module.

**c. Labels, arguably better now.** `let r = id((1, 2)) in
let s : (a=Int, b=Int) = r in s.a` was accepted and stuck. It is now an error,
and still stuck.

### 3. Evaluation walks the body each time a type abstraction is evaluated

`Evaluator` calls `TestMap.delayed(body, …)` at every `TypFun`, also when
there is no test in it. A local helper in a loop pays each time:

    let go = fun (n : Int) -> if n < 1 then 0 else
      let h = fun x -> (let y = (… 60 pairs …) in x) in 1 + go(n - 1) in go(100)

| | Steps | Evaluation |
|---|---:|---:|
| Base | 13,320 | 6.2 ms |
| Head | 13,320 | 111.3 ms |
| Head without this walk (experiment) | 13,320 | 11.4 ms |

The steps are equal, so the budgets and the table's "+0.2%" cannot show it.
When `h` is called too it is 179 to 378 ms, 289 without the walk. It also adds
one entry per test and evaluation to the test map. Which tests stand in a body
does not change in a run: that is a fact about the program, to be found once.

### 4. A mistake takes the polymorphism of its whole definition away

See question 2. It also changes values: in
`let p = (pick(1, d), 0) in (p, 9)` the first part is `true:Int`; with `oops`
for `0` it is `true`.

### 5. Definitions that nothing determines and that stay at `?`

| Program | Type at the head |
|---|---|
| `fun x -> fun (n : Int) -> if n == 0 then [] else x :: rep(x)(n - 1)` | `? -> Int -> [?]` |
| the same without the `x ::`, with `[x]` as the base case | `a -> Int -> [a]` |
| `fun (x, y) -> x` | `(a, b) -> a` |
| `fun (x, _) -> x` | `(?, ?) -> ?` |
| `fun ((x, y), z) -> x` | `((?, ?), ?) -> ?` |
| `let e = nil()` for `nil : () -> [a]` | `[a]` |
| `let e = []` | `[?]` |
| `id` in `module M : { let n : Int } = { let id = fun x -> x; … }` | `? -> ?` |

The first is the usual recursive function that builds a list. The wildcard and
the nested tuple come from `Inference.parameter`, which knows a name and a
tuple of names only. The last is not in the signature, so nothing written
takes precedence over it. Of these, the documents mention none. A binding of a
tuple also stays at `?`, which they do say.

### 6. The type that is shown cannot always be written

    let h = if true then compose(id, id) else id in (h(1), h(true))

is accepted with `h : a -> a`. With `let h : a -> a = …` it is an error at
`compose(id, id)`. So is `(let u = 1 in compose(id, id))`. The retry that
abstracts a computation under a written scheme is for an `Ap` at the top only
(`solve_anew`, the third case). Their law writes the shown type back, but of
six fixed definitions, none with this shape.

## The five questions

### 1. Forty programs

The appendix has all forty with type and value on both. Of these forty none is
newly rejected. The failures in finding 2 came from a second set of forty and
its reductions.

- Newly accepted: 38 (`k@<Int, Bool>`). 24 now gives 1 and was stuck.
- Another report: 20, an unused test (question 5).
- Every value that the base computed in the forty is the same.
- Types to look at: 02 shows `rev : a -> ?` for a function that needs a list;
  the body passes `xs` to a helper at `?`, so nothing says so. 22 shows
  `(a=a, b=b) -> (b, a)`: labels and type variables with the same letters are
  hard to read. Perhaps the choice of names should skip labels too.
- Names are otherwise good. An `a` in scope, or declared or written inside,
  is skipped (06 to 09), and after `z` comes `a1`.

Larger, real programs: all 107 `@code` and `@solution` parts of the tutorials,
and 142 programs made from tutorials and `hazel-programs/` by removing
annotations. There is **no new error and no changed test result** in either,
apart from `polymorphism.hz`, which uses the new feature and gets better.

### 2. The retry with `?`

It is always the definition that has the mark. The order of definitions does
not matter, and a mistake in a later one leaves the earlier ones alone:

    let f = fun x -> x in let g = fun y -> f(y) in let h = fun z -> (g(z), oops) in …

keeps `f` and `g` at `a -> a`; only `h` becomes `?`. But "definition" is
everything in it:

- a mistake in an inner definition also takes it from **all those around it**:
  `let outer = fun x -> let inner = fun y -> (y, true + 1) in inner(x)` gives `?`
  for both;
- a definition beside the mistaken one stays polymorphic itself, but sees the
  outer parameter as `?`;
- in `(id=fun x -> x, k=fun x -> (x, oops))` both functions lose it;
- in `let a = (id(1), oops)` the first part is no longer `Int`, and so it is
  for all that use `a`;
- members of a module are independent.

The mistake need not have to do with the types: an unbound name is enough. So
while typing, the type jumps:

| Typed so far, after `let id = fun x -> x in let g = fun y ->` | `g` |
|---|---|
| `(i` | `? -> ?`, error |
| `(id` | `a -> b -> b` |
| `(id(y` | `a -> a` |
| `(id(y),` | `a -> (a, ?)` |
| `(id(y), i` | `? -> (?, ?)`, error |
| `(id(y), id` | `a -> (a, b -> b)` |
| `(id(y), id(1` | `a -> (a, Int)` |

`id` keeps `a -> a` all the time, and no error appears that the
base does not show. Retrying
only for marks that the inferred types bring in, and not for those that the
gradual walk has as well, would end the jumping and most of finding 1.

### 3. Duplicated or special code

**The cache repeats #3609.** `DefinitionWalk` does the same job: keep a
definition's infos, compare the inputs, and move the infos to the new context
with `Ctx.retail`. `reuse_definition` is its `map_infos`, `same_ancestors` its
`same_parents`, `previous_definition` its `bindings`. #3609's is better in two
ways that matter:

- It compares the names that a definition uses. This one compares the whole
  context, and entries other than variables as objects. **After any `type` it
  never hits**: 100 definitions take 24.7 ms after an edit, and 76.5 ms with
  `type T = Int in` before them. The base takes 27 ms for both. So with a type
  declared first, an edit costs 2.8 times as much as before this step.
- It belongs to one editor and goes with it. This one is a global table that
  holds up to 2,048 definitions with their maps, of any program.

I did not find a stale answer: 4,338 edits of single names, literals and types
in my programs, each compared with the program under new ids, differ only for
two programs with a syntax error, and those differ on the base too. Written
without the error they agree. No test checks this invariant, though: the suite
counts how much is reused. `scope` is not compared, though `is_same` for the
other cache does; the comment says only that the term and the context decide.
I would drop this cache when #3609 is below, and not maintain both.

**Where it is decided what is generalized.** The names go through the existing
`quantify`/`wrap_exp`, as was wanted, and there is no second kind of
quantifier. The decision is in several places: the condition at `go_def` in
`let_binding`, `Inference.parameter`, `classes_in` in `next`, and three
retries (`go(false, …)`, `gradual`, and `allow_generalization=false` for a
recursive binding). For one form only: `Ap` (finding 6), tuples of names
(finding 5), `Var` and `Dot` for an instance where the type has a meet, and
the case for implicit binders in `Typ.subst` that opens labels again.

**`test/Programs.re`** is #3538's generator, not a new one, but through #3551
(`pbt/never-stuck`): it is 11 lines added and 122 removed from the version at
`3e409d91ee`, and matches no version of #3538. It was copied, not merged. The
branch then changed it, so it will conflict. `Test_Programs`, with the law
that its programs are well typed, was left out. The suite calls only
`gen_typed`, `parse` and helpers. `Programs.gen` was used for the comparison
in the document and **no test runs it**, nor the new
`gen_quantified_definition`.

The property for finding 2 is "a program that is accepted with `: ?` on its
definitions is accepted without, with the same value". Their law has it for
one identity-like definition. It misses 2a and 2b because no call has a `?`
beside a known type, and no module is used as a value.

### 4. The slower pastes, and colors.hz

| Release, ms, median of 6 | Their base `6384e08263` | `77e88594f1` | Before generalization | Head |
|---|---:|---:|---:|---:|
| paste/list64 | 3.58 | 4.60 | 4.72 | 5.33 |
| paste/tuple64 | 4.41 | 3.93 | 3.94 | 3.92 |
| paste/list256 | 8.89 | 14.41 | 14.36 | 14.80 |
| paste/tuple256 | 9.37 | 13.78 | 14.20 | 14.94 |

**The pastes are not this step.** They were slower before it. By bisection
along the first parents it is `79ab755c78`, the merge of
`try/hole-inference-1` into the second step (10.6 to 13.4 ms); that merge
changes 65 files of the editor. I did not look further into it. My factor for
list256 is 1.6, not 2.6.

**colors.hz is this step.** From scratch 107,088 to 114,540 steps (+7.0%),
after the edit 22,358 to 24,221 (+8.3%).

The other way round, the gains in their table are not this step's:
`module-signatures.hz` and `modules.hz` have 2,386 and 1,505 steps on both.
Against `77e88594f1` all of `hazel-programs/` goes from 1,424,721 to 1,433,107
(+0.6%). What the table misses is checking: 100 unannotated definitions take
72 ms cold, against 29.

### 5. Tests in definitions that nothing uses

**No program in `hazel-programs/` has one.** Two have a test in a definition,
`errors-using-tables-browngetacne.hz` and
`errors-using-tables-employeetodepartment.hz`; both run. Nothing changes in
the 74 programs, except `polymorphism.hz` (one unfinished to none), whose text
is this branch's. No tutorial changes either.

The rule for a user's own program is hard to explain, though:

| Program, then `in 0` | Base | Head |
|---|---|---|
| `let f = (test 1 == 2 end; fun x -> x)` | 1 failed | 1 unfinished |
| `let f = (test 1 == 2 end; fun x -> x + 1)` | 1 failed | 1 failed |
| `let f = (test 1 == 2 end; fun x -> (x, oops))` | 1 failed | 1 failed |
| `let f = fun x -> (test 1 == 1 end; x)` | not listed | 1 unfinished |
| `let f = fun x -> (test 1 == 1 end; x + 1)` | not listed | not listed |

A failing test turns into an unfinished one because of what the function after
it does with its parameter.

## What is right without doubt

- The basic case: a definition that leaves its type open gets `a -> a` through
  the quantification that annotations have, takes `@<…>`, and works at several
  types, also as a member of a module.
- `?` as the way out at the definition works each time I tried it.
- An undetermined argument that reaches no definition runs at `?` without an
  error, and the inspector shows `Option(a)` and `[a]` for it.
- Polymorphic recursion falls back to `?` and keeps its value.
- Names, shadowing and a written `a` in an inner annotation.
- The tutorials and the stripped programs: no new error, no changed test.
- The quick suite passes on the head and on the merge with `77e88594f1`, and
  so do the 26 performance budgets.
- The document is honest about repeated computation. Its numbers are right:
  I also get 134,457 steps at depth 10, against 1,376 on the base.

## What a maintainer should look at himself

Decide first whether an inferred `(a, a) -> a` may reject or break a call that
has a `?` in it (finding 2a). It is not a slip in the code: it follows from
giving definitions the types that annotations have, and it is the price of
having no second mechanism. The other choice is that an argument with a `?`
makes the shared variable `?`. Then look at `Inference.solve_anew`, and there
at when to retry: finding 1, the jumping types and most of question 2 come
from these forty lines. Last, decide whether the cache in `Statics.re` waits
for #3609. The rest can be repaired without a decision.

## What I did not try

The stepper, the browser, derivations, other seeds than 42, the slow tests and
the scaling families; whether the fault in 1 can be repaired as I suggest;
memory held by the cache; and the full performance comparison (I ran its
paste, step and `colors.hz` parts).

## Appendix: the forty programs

`=` where base and head agree. Types are of the definitions, in order. 36 does
not end on either: a `let` is recursive, my mistake. 15 is a projector and not
bound as a name; 16 has a livelit.

    # 01 mutual recursion through a tuple, polymorphic in the element
    let (evens, odds) = (fun xs -> case xs | [] => [] | x :: ys => x :: odds(ys) end, fun xs -> case xs | [] => [] | x :: ys => evens(ys) end) in (evens([1,2,3]), evens(["a","b"]))
      types  =  pattern : (? -> [?], ? -> [?])
      =      value [1, 3], ["a"]

    # 02 nested recursion with accumulator
    let rev = fun xs -> let go = fun (ys, acc) -> case ys | [] => acc | z :: zs => go(zs, z :: acc) end in go(xs, []) in (rev([1,2,3]), rev([true,false]))
      base   rev : ? -> ?; go : (?, ?) -> ?
      head   rev : a -> ?; go : (?, ?) -> ?
      =      value [3, 2, 1], [false, true]

    # 03 recursion that carries but never reads its parameter
    let times = fun (n : Int) -> fun x -> if n < 1 then [] else x :: times(n - 1)(x) in (times(2)("a"), times(2)(3))
      types  =  times : Int -> ? -> [?]
      =      value ["a", "a"], [3, 3]

    # 04 definition using the enclosing parameter
    let outer = fun x -> let pairup = fun y -> (x, y) in (pairup(1), pairup(true)) in (outer("s"), outer(2))
      base   outer : ? -> ((?, ?), (?, ?)); pairup : ? -> (?, ?)
      head   outer : a -> ((a, Int), (a, Bool)); pairup : b -> (a, b)
      =      value "s", 1, "s", true, 2, 1, 2, true

    # 05 inner definition constrained by the enclosing parameter
    let outer = fun x -> let same = fun y -> if true then x else y in same(x) in (outer(1), outer("a"))
      base   outer : ? -> ?; same : ? -> ?
      head   outer : a -> a; same : ? -> a
      =      value 1, "a"

    # 06 type alias named a in scope
    type a = Int in let id = fun x -> x in (id(1), id(true))
      base   id : ? -> ?
      head   id : b -> b
      =      value 1, true

    # 07 type alias named a declared after use in the same definition
    let f = fun x -> type a = Int in let one : a = 1 in (x, one) in f(true)
      base   f : ? -> (?, Int); one : Int
      head   f : b -> (b, Int); one : Int
      =      value true, 1

    # 08 written a inside an inner annotation
    let f = fun x -> let g : a -> a = fun y -> y in g(x) in (f(1), f(true))
      base   f : ? -> ?; g : a -> a
      head   f : b -> b; g : a -> a
      =      value 1, true

    # 09 typfun a around an unannotated definition
    let k = typfun a -> fun (x : a) -> let id = fun y -> y in (id(x), id(1)) in k@<Bool>(true)
      base   k : poly a -> a -> (?, ?); id : ? -> ?
      head   k : poly a -> a -> (a, Int); id : b -> b
      =      value true, 1

    # 10 module without signature, member uses member
    module M = { let id = fun x -> x; let twice = fun x -> (id(x), id(x)); let n = twice(3) } in (M.n, M.twice(true))
      base   id : ? -> ?; twice : ? -> (?, ?); n : (?, ?)
      head   id : a -> a; twice : a -> (a, a); n : (Int, Int)
      =      value 3, 3, true, true

    # 11 module with signature that says less
    module M : { let id : Int -> Int } = { let id = fun x -> x } in M.id(3)
      types  =  id : Int -> Int
      =      value 3

    # 12 module with signature, one member not in it
    module M : { let n : Int } = { let id = fun x -> x; let n = if id(true) then id(1) else 0 } in M.n
      types  =  id : ? -> ?; n : Int
      =      value 1

    # 13 module type member and definition
    module M = { type T = + A + B(Int); let wrap = fun x -> [x]; let xs = wrap(A) } in (M.xs, M.wrap(1))
      base   wrap : ? -> [?]; xs : [?]
      head   wrap : a -> [a]; xs : [T]
      =      value [A], [1]

    # 14 module nested in module
    module M = { module N = { let const = fun x -> fun y -> x }; let c = N.const(1) } in (M.c("a"), M.N.const(true)(2))
      base   const : ? -> ? -> ?; c : ? -> ?
      head   const : a -> b -> a; c : a -> Int
      =      value 1, true

    # 15 livelit inside a definition
    let f = fun x -> (x, ^check(true)) in (f(1), f("a"))
      types  =  f : ? -> (?, ?)
      =      error Variable check is not bound  ⟪^check⟫; value 1, ^check(true), "a", ^check(true)

    # 16 slider livelit in a computed polymorphic definition
    let f = (let n = ^slider(50) in fun x -> (x, n)) in (f(1), f(true))
      base   f : ? -> (?, Int); n : Int
      head   f : a -> (a, Int); n : Int
      =      value 1, 50, true, 50

    # 17 probe on the parameter
    let f = fun x -> ^^probe(x) in (f(1), f(true))
      base   f : ? -> ?
      head   f : a -> a
      =      value 1, true

    # 18 theorem beside definition
    let id = fun x -> x in theorem t = id(1) == 1 in t
      base   id : ? -> ?; t : Bool
      head   id : a -> a; t : Bool
      base   value proof_object (fun x: -> x)(1) == 1 end
      head   value proof_object (fun x:a:a -> x)(1) == 1 end

    # 19 test inside a polymorphic function
    let f = fun x -> (test 1 + 1 == 2 end; x) in (f(1), f(true))
      base   f : ? -> ?
      head   f : a -> a
      =      value 1, true; 1 tests: 1 pass 0 fail 0 unfinished

    # 20 test in an unused computed definition
    let f = (test 1 == 2 end; fun x -> x) in 5
      base   f : ? -> ?
      head   f : a -> a
      base   value 5; 1 tests: 0 pass 1 fail 0 unfinished
      head   value 5; 1 tests: 0 pass 0 fail 1 unfinished

    # 21 labeled tuple of functions
    let ops = (id=fun x -> x, k=fun x -> fun y -> x) in (ops.id(1), ops.k(true)(2))
      base   ops : (id=? -> ?, k=? -> ? -> ?)
      head   ops : (id=a -> a, k=b -> c -> b)
      =      value 1, true

    # 22 labeled parameters
    let f = fun (a=x, b=y) -> (y, x) in f(a=1, b=true)
      base   f : (a=?, b=?) -> (?, ?)
      head   f : (a=a, b=b) -> (b, a)
      =      value true, 1

    # 23 labeled result with an open entry
    let mk = fun x -> (val=x, tag=1) in (mk(true).val, mk("s").tag)
      base   mk : ? -> (val=?, tag=Int)
      head   mk : a -> (val=a, tag=Int)
      =      value true, 1

    # 24 labeled tuple passed through identity
    let id = fun x -> x in let p : (x=Int, y=Int) = id((1, 2)) in p.x
      base   id : ? -> ?; p : ?
      head   id : a -> a; p : (x=Int, y=Int)
      base   value 1, 2:x=Int, y=Int.x
      head   value 1

    # 25 partial application
    let add3 = fun (x, y, z) -> (x, y, z) in let f = add3(_, 2, _) in (f(1, 3), f(true, "a"))
      base   add3 : (?, ?, ?) -> (?, ?, ?); f : (?, ?) -> (?, ?, ?)
      head   add3 : (a, b, c) -> (a, b, c); f : (a, b) -> (a, Int, b)
      =      value 1, 2, 3, true, 2, "a"

    # 26 partial application of a builtin
    let f = string_sub(_, 0, _) in f("hello", 2)
      types  =  f : (String, Int) -> String
      =      value "he"

    # 27 unfinished definition body
    let f = fun x -> in f(1)
      base   f : ? -> ?
      head   f : a -> ?
      =      value

    # 28 unfinished: hole beside use
    let f = fun x -> (x, ) in (f(1), f(true))
      base   f : ? -> (?, ?)
      head   f : a -> (a, ?)
      =      value 1, , true,

    # 29 error inside a polymorphic definition
    let f = fun x -> let bad : Int = true in x in (f(1), f("a"))
      types  =  f : ? -> ?; bad : Bool
      =      error Expecting type Int but got inconsistent type Bool  ⟪true⟫; value 1, "a"

    # 30 unbound name inside
    let f = fun x -> (x, oops) in (f(1), f(true))
      types  =  f : ? -> (?, ?)
      =      error Variable oops is not bound  ⟪oops⟫; value 1, oops, true, oops

    # 31 case on the parameter
    let head = fun (xs, d) -> case xs | [] => d | x :: _ => x end in (head([1], 0), head([], "none"))
      types  =  head : (?, ?) -> ?
      =      value 1, "none"

    # 32 option with none
    type Opt = + N + S(Int) in let get = fun (o, d) -> case o | N => d | S(n) => n end in (get(S(1), 0), get(N, 2))
      types  =  get : (?, ?) -> Int
      =      value 1, 2

    # 33 higher order map unannotated
    let map = fun (f, xs) -> case xs | [] => [] | x :: ys => f(x) :: map(f, ys) end in (map(fun x -> x + 1, [1,2]), map(fun b -> !b, [true]))
      types  =  map : (?, ?) -> [?]
      =      value [2, 3], [false]

    # 34 function in a list
    let fs = [fun x -> x, fun y -> y] in case fs | f :: _ => (f(1), f(true)) | [] => (0, false) end
      base   fs : [? -> ?]
      head   fs : [a -> a]
      =      value 1, true

    # 35 equality on an open result
    let empty = [] in (empty == [1], 1 :: empty, "a" :: empty)
      types  =  empty : [?]
      =      value false, [1], ["a"]

    # 36 shadowed definition name
    let f = fun x -> x in let f = fun y -> (f(y), y) in f(1)
      base   f : ? -> ?; f : ? -> ((?, ?), ?)
      head   f : a -> a; f : ? -> ((?, ?), ?)
      =      value OUT OF WORK

    # 37 if with one branch annotated
    let f = if true then fun x -> x else fun (y : Int) -> y in f(3)
      types  =  f : Int -> Int
      =      value 3

    # 38 seq and type application by a user
    let k = fun x -> fun y -> x in k@<Int, Bool>(1)(true)
      base   k : ? -> ? -> ?
      head   k : a -> b -> a
      base   error Expecting type poly ? -> ? but got inconsistent type ? -> ? -> ?; a function is polymorphic only where its type is written, e.g. f : a -> a  ⟪k⟫; value (fun x: -> (fun y: -> x)) @< Int, Bool > (1)(true)
      head   value 1

    # 39 type application at the wrong number of arguments
    let id = fun x -> x in id@<Int, Bool>(1)
      base   id : ? -> ?
      head   id : a -> a
      base   error Expecting type poly ? -> ? but got inconsistent type ? -> ?; a function is polymorphic only where its type is written, e.g. f : a -> a  ⟪id⟫; value (fun x: -> x) @< Int, Bool > (1)
      head   error The polymorphic value takes 1 type argument, got 2  ⟪id @< Int, Bool >⟫; value 1

    # 40 definition returning a module function
    module M = { let mk : a -> [a] = fun x -> [x] } in let g = M.mk in (g(1), g(true))
      types  =  g : a -> [a]; mk : a -> [a]
      =      value [1], [true]

