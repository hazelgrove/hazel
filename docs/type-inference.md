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
`mk@<Int, ?>(1)`. While solving, an open `b` can still take evidence.
Once defaulted, it is stored just like a supplied `?`.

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

Labels can reach a literal through another call. In
`let o : Option((a=Int,b=Int)) = id(Some(b=2,a=1)) in o`, the expected
type first meets the result of `id`. The solver compares it with the
option given to `id` while the payload type is still open. The tuple
can then take its field order from the annotation.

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

An expected type of one named field can put that label around a
value only when the value has no labels of its own. With
`p = (a=1,2)` and `q = (b=p)`, `id([p,q])` keeps both entries as they
are, in either order. Naming the tuple, returning it from a call or
casting it through `?` never adds `b` around `p`. Write `(b=p)` to
construct that tuple. A module has members, so it can be the value
of a field just as a number can.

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

When `v` has type `?`, `Some(v)` has type `Option(?)`. Matching it
binds the payload at `?` even if different branches use it at different
types. Each join takes its elements together. In `[None, ?, Some(3)]`,
`Some(3)` supplies `Int`. In `if b then v else None`, only `v` speaks
for the payload, so it stays `?` through a later match.

## Constructors and joins

`Some(3)` means `Some@<Int>(3)`. An expected sum still selects the
declaration, even if another type has a constructor with the same name.
If it names the owning type applied to arguments, those are the
constructor's arguments. This includes a written `Option(?)`.
An open variable of an enclosing call is still to be found. For
`f : (Option(a), a) -> a`, the payload in `f(Some((1,2)), ("s",2))`
gives `(Int,Int)` and the error is at `"s"`, as with the arguments
written. In `f(None, (1,2))` the second argument supplies the type.

Otherwise a constructor inside an expression is a use on the first walk.
This includes a scrutinee, an argument and the body of a function.
The same rule applies to a polymorphic sum reached through a name,
as in `let n = None in case n | None => 0 | Some(x) => x end`.
The use of `x` beside `0` determines the argument of `n`.

The whole of a definition can keep its polymorphic type. So can a constructor
where a polymorphic type is expected, including the head of an explicit
type application. For example `let f : ? = Some in f@<Int>(3)` returns `Some(3)`.

For `Either(a,b)`, `L(1)` gives `Int` for `a` and leaves `b` open. It runs as
`L@<Int,?>(1)`. In `[L(1), R(true)]` each element supplies the other's
argument. A parameter may occur
nowhere in the body of a type. Structural comparison then learns nothing
about it. In `type P(a) = + E(Int) in let w : P(Int) = E(1) in [w,E(2)]`
the solver can still read `Int` from the name `P(Int)` beside `E(2)`.

A recursive payload keeps the family's name and arguments. For example,
in `type T = rec R -> abs a -> rec S -> + Leaf + One(R(a)) + Two(S)`,
`R` stands for `T` and `S` for `T(a)`. This lets `Two(Leaf)` at `T(Int)`
give the same argument to both constructors.

In `[None, Some(3)]`, the two uses have types `Option(?1)` and
`Option(?2)` on the first walk. The list relates their arguments, and
the payload supplies `Int`. This also works through `::`, `@`, branches,
equality and nested expressions. No branch has to wait for the next one
to discover the use. A polymorphic function such as `id` can still need
the join itself to ask for an instance in `[id, fun (x : Int) -> x]`,
`id :: [fun (x : Int) -> x]` or `[id] @ [fun (x : Int) -> x]`.

A labeled type beside a payload can give it its labels, as in
`p == Some((1,2))` for `p : Option((a=Int,b=Int))`.

An inferred instance follows the name the other elements give the list
when they already determine its type. Given `type Found = Option(Int)`
and `f : Found`, both `[f, None]` and `[Some(1), f]` have type `[Found]`.
The same holds for `[f, z(1)]` when `z : a -> Option(a)`.

See [the constructor programs](constructor-inference.md) for the written
versions, errors and values.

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
  same inputs as at the last walk, statics reuses that result. A second
  walk can rebuild a local binding. It still counts as the same binding
  when the entry, including its id and type, is identical.

## Cost

A definition in which nothing is left out is walked once, and notes nothing. One
with uses is walked once more, and again where a use only shows when another is known,
as in `id(id)(1)`, where the first `id` is found to give a `poly`. After 50 walks the
uses that are left are refused with an error that says so.

Statics walks the whole program at each edit, so there is nothing yet that would
solve only the definition that changed. The rule above is what this needs.

## What it does not do

- It finds no arguments for a function that is expected where a `?` is, as `id` in
  `map([1], id)` with the current builtin type.
  A polymorphic value passed through `?` still takes explicit type arguments.
  When it meets a value argument instead, evaluation supplies one `?` per
  type parameter first. So after `let f : ? = id in`, both `f(3)` and
  `f@<Int>(3)` give 3.
- A parameter without an annotation, in a function whose type is what is looked for,
  keeps a `?` that only its uses would say: `id(fun x -> x + 1)` is
  `id@<? -> Int>`, as the function alone is a `? -> Int`.
- The patterns of a `case` say nothing of its scrutinee.
- The outer use cannot change what an inner use found from its arguments.
  In `apply(id((10,3)), sub)`, `id` has already chosen `(Int,Int)` when
  `apply` sees the parameter type of `sub`. Write
  `apply(id@<(a=Int,b=Int)>((10,3)), sub)` to make the two agree.
## Next step

Generalization of unannotated definitions belongs to the next step.
For now `[None, None]` has type `[Option(?)]` and `length([None, None])`
returns `2`. During solving, a supplied `?` is already an answer.
An argument without evidence can still learn from its uses. Once
inference defaults it, both are stored as `?`.

The planned rule generalizes every unannotated let over its open variables,
including a computed definition such as `let both = compose(id, id)`.
Such a definition can run again at each instance. A definition with no open
variables still runs once. Explicit arguments such as
`compose@<?, ?, ?>(id, id)` or an annotation `? -> ?` keep the corresponding
variables at `?`. An open variable inside an expression will run at `?`
and the inspector will show a fresh name for it, avoiding names already
in scope.
