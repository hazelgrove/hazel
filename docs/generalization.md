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
