# What belongs to a definition?

Solve each definition before looking at its users. A missing parameter type
starts as a question with an identity, like a missing type argument. The same
parameter has the same identity everywhere in its body. If its uses agree on
a type, use that type. If they disagree, require a dynamic operation (such as
calling an unknown function), or would give it a type containing itself, keep
`?`. A written `?` also settles a question, including every question equal to
it. An enclosing function's parameter belongs to that function.

Read the remaining questions from left to right in the type of an unannotated
definition. Give each a different name, starting at `a` and skipping names in
scope. Pass those names through the same implicit quantification as in
`let id : a -> a = fun x -> x`. The type gets a hidden `poly` and the definition
gets a hidden `typfun`. A recursive call sees the function before that step.
A module member follows the same rule. A tuple pattern can use this rule on
separate definitions only if the evaluator can still match the tuple once.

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

These are design predictions. Today means before generalization, with
unconstrained arguments defaulted to `?`. The type is for the binding or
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
|4|`let f = fun x -> x + 1 in f(3)`|? → Int|Int → Int|4|=|
|5|`fun x -> (x + 1, x && true)`|? → (Int,Bool)|=|function|=|
|6|`fun f -> (f(1), f(true))`|? → (?,?)|=|function|=|
|7|`fun x -> x(x)`|? → ?|=|function|=|
|8|`let f = fun x -> x.a`|? → ?|=|function|=|
|9|`let f(x) = 3 in use(f)`|? → Int|a → Int|(3,3)|=|
|10|`let f(x) = (x,x) in f(2)`|? → (?,?)|a → (a,a)|(2,2)|=|
|11|`let f(x) = fun y -> x in f(1)(true)`|? → ? → ?|a → b → a|1|=|
|12|`let f(x) = if true then x else f(x) in f(2)`|? → ?|a → a|2|=|
|13|`module M = { let f(x) = x } in use(M.f)`|? → ?|a → a|(1,true)|=|
|14|`let (f,g) = (i,i) in (f(1),g(true))`|? → ? each|a → a if separable|(1,true)|=|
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
|34|`let f = (test false end; i) in 0`|? → ?|a → a|one failure|one test|
|35|`let f(x) = (test x == 1 end; x) in (f(1), f(2))`|? → ?|Int → Int|one failure|=|
|36|`let f = (1; i) in use(f)` (probe 1)|? → ?|a → a|one sample|two samples|
|37|`let f = i in let a1 = pair(f,f) in let a2 = pair(a1,a1) in 0`|Int|=|0|=|
|38|`let outer(x) = let y = x in y in use(outer)`|? → ?|a → a|(1,true)|=|
|39|`let f = i in let g = i in g(1)` (edit 1 to 2)|? → ?|a → a|2|=|
|40|`let f1 = i in … let f1000 = i in f1(1)`|? → ?|a → a|1|=|

The compatibility check matters even when a type looks better. For example
`let f(x) = x + 1 in if true then 0 else f(false)` returns 0 today.
Checking every caller against a stricter domain would reject it. Keep gradual
checking wherever sharpening an inferred type would change existing behavior.
