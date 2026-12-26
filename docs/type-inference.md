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

An argument that nothing says is an error at the use, and not `?`: the use is
refused, and the last walk gives it its `poly` type and the error.

## Which fact counts

What is _given_ counts first: `let b : Bool = id(1)` is `id@<Int>` with an error at
the application. What is _expected_, or stands beside in a list, an `if`, a `case` or
an `==`, only fills in what is not given, and is dropped where it disagrees, so
that the error is where it is with `@<...>` written. Two things given that do not
agree, as in `pair(1, true)` for `(a, a) -> a`, are an error at `pair`.

A tuple literal can still take its labels from a type. In
`map([(10, 3), (b=1, a=2)], sub)`, `sub` takes an `(a=Int, b=Int)`. On the
next walk statics gives the first tuple its labels and puts the second in
order, just as with that type written. The result is `[7, 1]`. A variable
in the list can give the type too. One literal cannot give another its
labels. Where the labels agree, the entries meet in place.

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
A deferred argument `_` supplies no type. In `xs |> map(_, fun x -> x.a)` the
type of `xs` determines the element type, and then the type of the field.

The [builtin examples](../test/goldens/builtins.tsv) give the old and new
signatures, then a call with its type arguments, result type and value.
In these signatures `?=` denotes an implicit slot for any label. Unlike
a hole written in a program, it never has to wait for a label at a cast.

Operations that compute a tuple from labels, such as `pivot_table`, still
use gradual types.

The [examples](../test/goldens/builtins.tsv) give the signatures, written
calls, types and values. The tests remove the type arguments of functions
and compare both programs. Constructor arguments stay written.

## A definition

Each of these is solved by itself, with nothing left open at its end:

- the definition of a `let` and of a module's item, and the first part of `e1; e2`;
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
`Int`. The definition of `y` is solved for the `x` that it is given: at `?1` as
`id@<?1>`, and at last, when `?1` is known, as `id@<Int>`. What holds is that the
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
  that `n` nested definitions would be walked `2^n` times. The walk around keeps
  what was found for each definition in it, with the types that depended on, and
  one that begins with the same types is walked once.

## Cost

A definition in which nothing is left out is walked once, and notes nothing. One
with uses is walked once more, and again where a use only shows when another is known,
as in `id(id)(1)`, where the first `id` is found to give a `poly`. After 100 walks the
uses that are left are refused with an error that says so.

Statics walks the whole program at each edit, so there is nothing yet that would
solve only the definition that changed. The rule above is what this needs.

## What it does not do

- It finds no arguments for a function that is expected where a `?` is, as `id` in
  `let f : ? -> Int = fun _ -> 1 in f(id)`, nor for one that only stands beside
  others, in a list or in the branches of an `if` or a `case`: `[id, fun (x : Int) -> x]`.
- A parameter without an annotation, in a function whose type is what is looked for,
  keeps a `?` that only its uses would say: `id(fun x -> x + 1)` is
  `id@<? -> Int>`, as the function alone is a `? -> Int`.
- The patterns of a `case` say nothing of its scrutinee.
- A constructor's type arguments are still found by
  `ConstructorStaticsHelpers.instantiation_args_for`, from the type that is expected.
- A definition without an annotation is not made polymorphic.
