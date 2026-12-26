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

## Constructors and joins

`Some(3)` means `Some@<Int>(3)`. An expected sum still selects the
declaration, even if another type has a constructor with the same name.
If it names the owning type applied to arguments, those are the
constructor's arguments. This includes a written `Option(?)`.
Otherwise the constructor has its declared type, and the same rule that
instantiates `id` instantiates `Some`. A bare polymorphic value can stay
polymorphic. For example `let f : ? = Some in f@<Int>(3)` returns `Some(3)`.

A use must determine every parameter. For `Either(a,b)`, `L(1)` gives
`Int` for `a` and reports that `b` is missing. In `[L(1), R(true)]` each
element supplies the other's missing argument. A parameter may occur
nowhere in the body of a type. Structural comparison then learns nothing
about it. In `type P(a) = + E(Int) in let w : P(Int) = E(1) in [w,E(2)]`
the solver can still read `Int` from the name `P(Int)` beside `E(2)`.

A recursive payload keeps the family's name and arguments. For example,
in `type T = rec R -> abs a -> rec S -> + Leaf + One(R(a)) + Two(S)`,
`R` stands for `T` and `S` for `T(a)`. This lets `Two(Leaf)` at `T(Int)`
give the same argument to both constructors.

In `[None, Some(3)]`, the elements initially have no meet. The list needs
an instance of the polymorphic value `None` to go with the monomorphic
`Some(3)`. This can also happen at a branch, at equality, or in matching
fields of tuples. Statics repeats the walk with that use known, so an
enclosing call like `id([None, Some(3)])` never learns the failed meet.
Where the other side is still open, the solver gets their ordinary
agreement on the next walk. Where it is known, it supplies the expected
type. A labeled type beside a payload can give it its labels, as in
`p == Some((1,2))` for `p : Option((a=Int,b=Int))`.

An inferred instance follows the name the other elements give the list
when they already determine its type. Given `type Found = Option(Int)`
and `f : Found`, both `[f, None]` and `[Some(1), f]` have type `[Found]`.
The same holds for `[f, z(1)]` when `z : a -> Option(a)`.

See [the constructor programs](constructor-inference.md) for the written
versions, errors and values.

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
  `map([1], id)` or `map([1], Some)` with the current builtin type.
- A parameter without an annotation, in a function whose type is what is looked for,
  keeps a `?` that only its uses would say: `id(fun x -> x + 1)` is
  `id@<? -> Int>`, as the function alone is a `? -> Int`.
- The patterns of a `case` say nothing of its scrutinee.
- A definition without an annotation is not made polymorphic.
