# Type arguments that are left out

`let id : a -> a = fun x -> x in id(1)` means `id@<Int>(1)`. Statics finds the
`Int` and writes it into the elaboration, with an implicit id, as it does the
`poly` and the `typfun` of `id` (`ImplicitQuantification`). So evaluation, the
stepper and the printer see an ordinary type application, and the setting
"Implicit quantifiers" shows or hides it.

## One example

1. `id` has the type `poly a -> a -> a`, and an application expects a function
   there. That does not fit, so this is a _use_ (`Inference.instantiate`): `id`
   gets the type `?1 -> ?1`, where `?1` is an _unknown_, `Unknown(Open(id, path))`.
2. Statics goes on as always. `?1` is a `?` to it: it fits everything. At `1` it
   notes the fact that an `Int` was given where `?1` was expected
   (`Inference.fits`, called where statics compares the two types).
3. The definition ends with an unknown in it, so its walk does not count. `Solver`
   reads the facts: `?1` is `Int`.
4. The definition is walked again, where `id` now has the type `Int -> Int`. No
   unknown is left, and this walk is the result. It is the walk of
   `id@<Int>(1)`: types, errors and elaboration are those of that program.

When nothing more can be learned, a type argument with no evidence
becomes `?`. For example, with `mk : a -> [b]`, `mk(1)` runs as
`mk@<Int, ?>(1)`. The solver distinguishes this open `b` from one that
was given a `?`. Both elaborate to `?`. At the function the inspector shows
the free variable `b` for the former and `?` for the latter.

If an argument cannot fit even then, the ordinary error stands at the
argument, as in `len@<?>(3)` for `len : [a] -> Int`. Two incompatible
answers, a type that would contain itself or one that would leave its
scope still give an error at the use.

## Which fact counts

What is _given_ counts first: `let b : Bool = id(1)` is `id@<Int>` with an error at
the application. What is _expected_, or stands beside in a list, an `if`, a `case` or
an `==`, only fills in what is not given, and is dropped where it disagrees, so
that the error is where it is with `@<...>` written. Two things given that do not
agree, as in `pair(1, true)` for `(a, a) -> a`, are an error at `pair`.

A tuple literal can still take its labels from a type. In
`map([(10, 3), (b=1, a=2)], sub)`, `sub` takes an `(a=Int, b=Int)`. On the
next walk statics gives the first tuple its labels and puts the second in
order, just as with that type written. The result is `[7, 1]`.

This works at each part of a tuple or list. Suppose `p = (a=1, b=2)` and
`pair : (a, a) -> [a]`. In `pair(([(10,3)],0), ([p],1))`, the first entry
of each argument is a list. Its element type comes from `p`, so the result
starts with `([(a=10,b=3)],0)`. The same rule applies across the branches
of an `if` or a `case`, and through `::` and `@`.

A type given by a variable, an annotation or a function result takes
precedence at that part. One literal cannot give another its labels.
Where the labels agree, the entries meet in place. When the types of
values disagree, a list can still have element type `?`. For example,
`id([p,true])` is `id@<[?]>([p,true])`. At `[?]` the elements keep
their own labels.

Where one part of a type does not fit, the others still say what they have
(`Typ.unknown_parts`): with `f : (a, Int) -> a` and `p : (Int, Bool)`, `f(p)` is
`f@<Int>(p)`, and the error is at `p`.

A type name can also give an argument that the structure leaves open.
For `type Q(u) = + Q(Int)`, the body has no `u`. When `add` takes
`(Q(u), Q(u))` and `a : Q(Int)`, `add(a, a)` is `add@<Int>(a, a)`.
Arguments, lists and branches use the same lookup through aliases.
Evidence from the structure still takes priority, since `Q(Int)` and
`Q(Bool)` have identical bodies.

Where one use is an argument of another, the inner one is found first, from its own
arguments, and is then given to the outer: in `pair(id(1), true)` `id` is
`id@<Int>`, and only `pair` has an error. What the outer one says of the inner one is
expected.

What a rule takes from an unknown (what a function takes or returns, an element, an
entry, a field, the argument of a constructor's type) is that part of what the
unknown is found to be, in the same solution: in `case id([1]) | x :: _ => id(x) ++ "a"`
the second `id` is given the `Int` of the first, so it is `id@<Int>`, and the error is
at `id(x)`. A use that is given a part that is not known yet waits for the next walk.

A given `?` gives `?`: `id(?)` is `id@<?>`, and `id([])` is `id@<[?]>`. An expected
`?` says nothing.

## Builtins

The list, option and pair functions use the same rule as a definition with a
type annotation. For example, `map` has type `poly a, b -> ([a], a -> b) -> [b]`.
In `map([1, 2], fun x -> x + 1)`, the list gives `a` and the body of the function
gives `b`. The elaboration calls `map@<Int, Int>`. A builtin passed to another
function can also be an instance, as in `map([[1], [2, 3]], length)`.

`fst` and `snd` read by position. Their entry types are parameters and their
labels are open, so `fst((x=1, y=true))` and `fst((1, true))` both give an
`Int`. In `map([(x=1, y=true)], fst)` the list can supply both labels and types.
In `xs |> map(_, fun x -> x.a)` the
type of `xs` determines the element type, and then the type of the field.

The pairs read by `assoc`, `assoc_opt`, `mem_assoc`, `unzip` and `split`
also accept any labels. `remove_assoc` returns pairs, so its input must
have the same unlabeled type as its output.

The [builtin examples](../test/goldens/builtins.tsv) give each signature,
a call with its type arguments, the result type and value.
In these signatures `?=` denotes an implicit slot for any label. Unlike
a hole written in a program, it never has to wait for a label at a cast.
The inspector shows the ordinary positional type, e.g. `(Int, Bool)`.
That annotation only accepts unlabeled pairs. Leave it out to accept
either kind of pair.

Operations that compute a tuple from labels, such as `pivot_table`, still
use gradual types.

The tests remove the type arguments of functions
and compare both programs. Constructor arguments stay written.

## A definition

Each of these is solved by itself, with nothing left open at its end:

- the definition of a `let` and of a module's item, the statement of a `theorem`, and
  the first part of `e1; e2`;
- the scope of a `let`, `type`, `use` or `theorem`, where that `let` is itself all
  of a definition or of such a scope;
- the whole program.

Everything else belongs to the definition around it: the body of a function, and
the scope of a `let` that is an operand or an argument, `f((let x = 1 in id(x)))`,
as `f` waits for its type. So in

    let f = (let g = E1 in E2) in E3

`E1`, `E2` and `E3` are three definitions. No later code can change `E1`: when `E2`
is walked, `g` has a type without unknowns.

There is one exception to "code after a `let` changes nothing in it", and it is no
matter of the solver. In

    ap(fun x -> let y = id(x) in x + 1)

for `ap : (a -> b) -> (a -> b)`, `x` has the type `a` of `ap`, which `x + 1` says is
`Int`. While `x` has the open type `?1`, statics walks the definition of `y`
for its type and facts as part of the enclosing walk. It solves the definition
independently once `x` is known, finding `id@<Int>`. This keeps each level of
nested callbacks from repeating the work of all those below it. The
types and errors in a definition depend on it, on the type expected of it and on
the types of the variables it uses, and on nothing else.

- **Recursive functions** need nothing of their own. The name has its annotation's
  `poly` type in the definition, too, so each recursive call is a use as any
  other, also at another type (`len([[x]])` in `len : [a] -> Int`).
- **The passes over a recursive `let` without an annotation** ask for types only
  and leave out parts whose type does not matter for that
  (`parts_type_ignores`, as the argument of an application). With an unknown
  around they do matter: the argument is what says it. `Inference.is_needed` has
  them walked where they can say something, and only there.
- **Definitions in definitions.** A walk that is repeated repeats what is in it, so
  that `n` nested definitions would be walked `2^n` times. So all that are in one
  definition share what was found for each of them, with the types that depended
  on, and one that begins with the same types is walked once. If it is given the
  very same as at the last walk, not even that: what came of it is taken again.

## Cost

A definition in which nothing is left out is walked once, and notes nothing. One
with uses is walked once more, and again where a use only shows when another is known,
as in `id(id)(1)`, where the first `id` is found to give a `poly`. After 50 walks the
uses that are left are refused with an error that says so.

Statics walks the whole program at each edit, so there is nothing yet that would
solve only the definition that changed. The rule above is what this needs.

## What it does not do

- It finds no arguments for a function that is expected where a `?` is, as `id` in
  `let f : ? -> Int = fun _ -> 1 in f(id)`, nor for one that only stands beside
  others, in a list or in the branches of an `if` or a `case`: `[id, fun (x : Int) -> x]`.
  A polymorphic value passed through `?` still takes explicit type arguments.
  When it meets a value argument instead, evaluation supplies one `?` per
  type parameter first. So after `let f : ? = id in`, both `f(3)` and
  `f@<Int>(3)` give 3.
- A parameter without an annotation, in a function whose type is what is looked for,
  keeps a `?` that only its uses would say: `id(fun x -> x + 1)` is
  `id@<? -> Int>`, as the function alone is a `? -> Int`.
- The patterns of a `case` say nothing of its scrutinee.
- A constructor's type arguments are still found by
  `ConstructorStaticsHelpers.instantiation_args_for`, from the type that is expected.
  In `id([Some((1,2)), Some(p)])`, neither `Some` gives the other its
  argument type. Write `id@<[Option((a=Int,b=Int))]>` to give the first
  tuple those labels.
- The outer use cannot change what an inner use found from its arguments.
  In `apply(id((10,3)), sub)`, `id` has already chosen `(Int,Int)` when
  `apply` sees the parameter type of `sub`. Write
  `apply(id@<(a=Int,b=Int)>((10,3)), sub)` to make the two agree.
- A definition without an annotation is not made polymorphic.
