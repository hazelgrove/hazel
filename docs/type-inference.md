# Type arguments that are left out

`let id : a -> a = fun x -> x in id(1)` means `id@<Int>(1)`. Statics finds the
`Int` and writes it into the elaboration, with an implicit id, as it does the
`poly` and the `typfun` of `id` (`ImplicitQuantification`). So evaluation, the
stepper and the printer see an ordinary type application, and the setting
"Implicit quantifiers" shows or hides it.

A program can determine a **whole** type application, or a prefix of
several applications. Compare it with the program that writes those
arguments. The two have the same types at corresponding expressions,
the same errors and the same behavior. The comparison includes labels,
casts and the choice of a constructor declaration.

An arbitrary specialization can say more than the program. For example,
a bare definition of `None` keeps its polymorphic type. A use with no
evidence for its argument runs at `?`, and `None@<Int>` supplies an
additional constraint. Generalizing an unannotated definition and changing
the signatures of list builtins are separate questions.

## One example

1. `id` has type `poly a -> a -> a`. A value application needs an arrow.
   `Inference.instantiate` gives this occurrence of `id` the type
   `?1 -> ?1` with a fresh unknown, represented by `Unknown(Open(id, path))`.
2. That unknown fits everything for now. At `1`, statics compares the
   given `Int` with the expected `?1` and records the comparison
   (`Inference.fits`).
3. The first walk of the definition leaves an open argument. `Solver`
   reads the comparisons and finds that `?1` is `Int`.
4. Statics walks the definition again using `Int -> Int` at `id`. Only
   the last walk counts. It checks the same program as `id@<Int>(1)`.

When nothing more can be learned, a type argument with no evidence
becomes `?`. For example, with `mk : a -> [b]`, `mk(1)` runs as
`mk@<Int, ?>(1)`. While solving, an open `b` can still take evidence.
Once defaulted, it is stored just like a supplied `?`.

If an argument cannot fit even then, the ordinary error stands at the
argument, as in `len@<?>(3)` for `len : [a] -> Int`. Two incompatible
answers, a type that would contain itself or one that would leave its
scope still give an error at the use.

## Which fact counts

The argument of `id(1)` supplies `Int` even in `let b : Bool = id(1)`.
The error belongs at the application, just as with `id@<Int>(1)`.
An expected type or a neighbor in a list, an `if`, a `case` or an
`==` can fill the gaps where they agree. In `pair(1,true)` for
`pair : (a,a) -> a`, the two arguments themselves disagree about
`a`. That is an error at `pair`.

A type annotation can supply a prefix and leave the rest polymorphic.

```hazel
let first : poly a -> poly b -> (a,b) -> a = fun (x,_) -> x in
module M : { let g : (Int,b) -> Int } = { let g = first } in
M.g(1,true)
```

The signature asks for `first@<Int>`. The member can still take a type
argument, so the call is `M.g@<Bool>(1,true)`. It returns `1`. An
unrolling can expose the first `poly` of a recursive type. The checker
stops at a group that fits the expectation or at a recurring binder.

## Where a tuple gets its labels

Suppose `map : ([a],a -> b) -> [b]` and `sub : (a=Int,b=Int) -> Int`
subtracts the second field from the first. In
`map([(10,3),(b=1,a=2)], sub)`, the parameter of `sub` supplies the
labels. On the next walk statics labels the first tuple and puts the
second in order. The result is `[7,1]`.

The list and the callback can also supply different parts of the type.
In `map([(1,true)], fun (x=a,y=b) -> b)` the pattern names the fields.
The literal gives their types, so the application is at
`@<(x=Int,y=Bool),Bool>`. In the other direction, a positional
pattern can select from an already labeled pair without removing its
labels.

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
their own labels. The solver compares all the evidence before choosing
a field order. If `p = (a=1,2)` and `q = (b=1,2)`, neither wins in
`id([Some(p),Some(q),Some(3,4)])`. The last pair stays unlabeled in
every order.

An expected type of one named field can put that label around a
value only when the value has no labels of its own. With
`p = (a=1,2)` and `q = (b=p)`, `id([p,q])` keeps both entries as they
are, in either order. Naming the tuple, returning it from a call or
casting it through `?` never adds `b` around `p`. Write `(b=p)` to
construct that tuple. A module has members, so it can be the value
of a field just as a number can.

## Evidence in parts of a type

Even when a type comparison fails, it may determine an argument.
For `f : (a, Int) -> a` and `p : (Int, Bool)`, `f(p)` is
`f@<Int>(p)` with an error at `p`. For a signature,
`Typ.unknown_parts` compares the members with matching names and
kinds. A wrong or missing `y` still allows `x` to supply `Int` here.

```hazel
let f : { let x : a; let y : Int } -> a = fun m -> m.x in
let p = { let x = 1; let y = true } in
f(p)
```

A definition inside a function cannot narrow its parameter for other
uses. In `(fun m -> [(m,0),({},0)]; m.y)({let y=2})`, the list has a
local expectation for its elements. The second statement still sees the
original module and returns `2`.

A type name can also give an argument that the structure leaves open.
For `type Q(u) = + Q(Int)`, the body has no `u`. When `add` takes
`(Q(u), Q(u))` and `a : Q(Int)`, `add(a, a)` is `add@<Int>(a, a)`.
Arguments, lists and branches use the same lookup through aliases.
Evidence from the structure still takes priority, since `Q(Int)` and
`Q(Bool)` have identical bodies.

The same lookup works at a checked module path. In the following example
the body of `M.Q` is just `Int`, so the path and its argument are the
only evidence that the result is a list of booleans.

```hazel
module M = {type Q(u) = Int} in
let f : M.Q(a) -> [a] = fun _ -> [] in
f(1 : M.Q(Bool))
```

If a type leaves the scope of a callback, export its local aliases in
the scope of the call. For `f : (a -> Int) -> [a]`, the argument to
`f(fun x -> type T = Int in (x : T))` is `Int`. An inner abstract type
with no name or definition available at the call cannot escape.

An inner use first takes evidence from its own arguments. In
`pair(id(1),true)` the inner call is `id@<Int>(1)`, and only `pair`
has an error. The outer call supplies an expectation for the inner one.

A use may need the type of a list element, a field, a function parameter
or some other part of an unknown. That part is recorded in the path of
the unknown. In `case id([1]) | x :: _ => id(x) ++ "a" | [] => "" end`,
the second `id` takes the element type of the first result. It is
`id@<Int>` and the error is at `id(x)`. A use that needs a part that
is still open waits for the next walk.

## An open slot and a written question mark

`id(?)` is `id@<?>(?)` and `id([])` is `id@<[?]>([])`. A supplied
`?` also counts inside a type. In the following example both uses of
`x` are legal because the argument of `Some` supplies `[?]`.

```hazel
case Some(([] : [?])) | Some(x) => (1::x,true::x) | _ => ([],[]) end
```

An expected `?` says nothing. A deferral `_` supplies no type either.
For `f : (a,Int) -> a`, the value in `f(_,1)(x=1)` supplies
`(x=Int)` when it arrives.

When `v` has type `?`, `Some(v)` has type `Option(?)`. Matching it
binds the payload at `?` even if different branches use it at different
types. Each join takes its elements together. In `[None, ?, Some(3)]`,
`Some(3)` supplies `Int`. In `if b then v else None`, only `v` speaks
for the payload, so it stays `?` through a later match.

In `case None | Some(x) => (x + 1, x ++ "a") | None => (0, "") end`
the first use of `x` supplies `Int`. The string operation has an error,
as it does with `None@<Int>`. Writing `None@<?>` permits both operations.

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

List literals, `::` and `@` compare their elements together. In
`[None] @ [Some(1),Some(true)]` the two payloads disagree. Neither
chooses a type argument for `None`. The error belongs to the list, and
both payloads keep their values. With a `[?]` annotation the list is
allowed. A dynamic cast at a written `?` can still fail at run time.

See [the constructor examples](constructor-inference.md) and the
[executable comparisons](../test/Test_Inference.re).

## A definition

The solver finishes each of the following separately.

- The definition of a `let` or a module member, the statement of a
  `theorem`, and the first expression in `e1; e2`.
- The scope of a `let`, `type`, `use` or `theorem` when the enclosing
  expression is itself the whole of such a definition or scope.
- The whole program.

For example, in `let f = (let g = E1 in E2) in E3`, the three
expressions `E1`, `E2` and `E3` are separate definitions. When
statics reaches `E2`, the type of `g` has no open slots. In
`f((let x = 1 in id(x)))`, the enclosing call is waiting for the type
of `id(x)`, so the two calls are solved together. A function body also
belongs to the definition around it.

A definition can refer to a variable whose type is still open. Consider
`ap(fun x -> let y = id(x) in x + 1)` for `ap : (a -> b) -> (a -> b)`.
While `x` has the open type `?1`, statics walks the definition of `y`
for its type and facts as part of the enclosing walk. Once `x + 1`
establishes `Int`, statics solves the definition independently and
finds `id@<Int>`. It can reuse the result of a nested definition when
the inputs are the same on the next walk. A rebuilt binding still
counts as the same binding if its entry, including id and type, agrees.

In an annotated recursive function the name has its `poly` type in
the definition too. Each recursive call can have its own arguments,
as in `len([[x]])` for `len : [a] -> Int`. Preliminary checks of an
unannotated recursive `let` normally skip parts that cannot affect
its type (`parts_type_ignores`). With open slots, the argument of an
application can affect its type. `Inference.is_needed` identifies
the parts that still have to be walked. Facts from a preliminary
check are discarded when it is repeated.

## Cost

A definition in which nothing is left out is walked once, and notes nothing. One
with uses is walked once more, and again where a use only shows when another is known,
as in `id(id)(1)`, where the first `id` is found to give a `poly`. After 50 walks the
uses that are left are refused with an error that says so.

Each edit still causes a walk of the whole program.

## Limits

- A function where a `?` is expected can keep its polymorphic type,
  as `id` in `map([1], id)` with the current builtin type. A polymorphic
  value passed through `?` still takes explicit type arguments. When it
  meets a value argument instead, evaluation supplies one `?` per type
  parameter first. After `let f : ? = id in`, both `f(3)` and
  `f@<Int>(3)` give 3.
- An unannotated parameter keeps the type given by the function's
  expectation. In `id(fun x -> x + 1)` the function alone has type
  `? -> Int`, so the application is `id@<? -> Int>(fun x -> x + 1)`.
- A tuple whose labels are part of its value keeps them. If a function
  is meant to put a label around an arbitrary value, write that field
  explicitly, as in `let tag : a -> (x=a) = fun p -> (x=p) in tag(b=1)`.

## What stays open

For now `[None, None]` has type `[Option(?)]`. While solving, an
argument without evidence can still learn from its uses. Once it
defaults, it is stored as `?` like a supplied unknown.
