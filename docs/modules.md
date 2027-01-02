# Hazel Module System

A module is a value, written as items in curly braces. Its type is a
**signature**, written the same way in type position:

```
let m : { type T = Int; let x : T } = { type T = Int; let x = 1 } in m.x
```

A module supplies a definition for each of its types. A signature can
publish the definition with `type T = Int` or keep it private with `type T`.
Writing `type T = ?` leaves the definition unknown.

Signatures and labeled tuple types are distinct. For example, `{ let x : Int }`
and `(x=Int)` are inconsistent. The slides `modules.hz` and `module-signatures.hz`
in `hazel-programs/docs/reference/` give examples.

## Modules

```
{ let x = 1; let y = true }            -- two members
{ type T = Int; let x : T = 5 }        -- a type member
{ let m = { let x = 1 }; let y = m.x } -- a module inside a module
{ let a = 1; test a == 1 end }         -- an expression, for its effect
{}                                     -- the empty module
```

Put `;` between items. A trailing `;` leaves a hole for one more item.
In `{ let x = 1; }`, the hole can supply a missing member. A cast through
`?` may have to wait for that item. In the signature `{ let x : Int; }`,
the hole can declare more members, so the signature keeps them. Write
`{ let x : Int }` to keep only `x`.

An item can have any of these forms.

- `let pat = exp`. Each variable of the pattern is a member.
- `type T = typ`. A type member may have parameters: `type Box(a) = (a, a)` is
  used as `M.Box(Int)` (`docs/parameterized-types.md`).
- `module M = exp` binds a value whose name may be capitalized. For instance,
  `module N : Int = 1 in N` gives `1`. Ordinary patterns in `let`, `fun`, `case`
  and `fix` read a capitalized name as a constructor. Use a lowercase name
  to bind a module in a pattern.
- An expression, which is run and is no member.

A value sees the items before it. Where several bind one name the last is the
member, and the items between them see the earlier one.

In `{ let y = theorem t = true in 1 }`, the module exports `y` and the fact `t` stays local to the theorem’s body.

### Types that refer to each other

Type definitions in a module or signature can refer to one another in either order.

```hazel
module M = {
  type Tree = + Node(Int, Forest);
  type Forest = + Nil + Cons(Tree, Forest)
} in
let leaf : M.Tree = Node(1, Nil) in
case leaf | Node(n, _) => n end
```

This returns `1`. The two types mean the same as the entries of this recursive tuple.

```hazel
type Both = (tree = + Node(Int, Both..forest),
             forest = + Nil + Cons(Both..tree, Both..forest)) in
let leaf : Both..tree = Node(1, Nil) in
case leaf | Node(n, _) => n end
```

Following a cycle must reveal a type form. For example,
`{ type A = B; type B = [A] }` works because following the definitions
reaches a list. `{ type A = B; type B = A }` gives one error.
Nested modules have their own declarations. Values and modules become
available in order. A type alias can itself introduce constructors. In
`{type A=B; let x=X; type B=+ X}`, A brings X into scope before x.

In a type definition, if no preceding local type supplies a name, the
first local definition further down wins over an outer one. Write
`nonrec` to use only preceding items and outer names. A nonrec definition
cannot participate in a cycle.

```hazel
type T = Int in
module M = {
  type A = T;
  type nonrec B = T;
  let x : T = 1;
  type T = Bool
} in
((true : M.A), (M.x : M.B))
```

Here `M.A` is `Bool`, while `M.B` and `M.x` use the outer `Int`.
A literal re-export `type T = T` also uses the previous `T`. So does
`type T(a, b) = T(a, b)` with exactly the same parameters in order.
Without an earlier binding, that `T` is unbound. A re-export leaves
constructors unchanged. Like a nonrec definition, it cannot be part of
a cycle. For example, `{type T=[A]; type T=T; type A=T}` gets an error
because A names the re-export. Without the middle line A refers directly
to the list type and the cycle is legal.

The preceding-scope rule for a literal re-export also holds for
`type … in` outside modules. Other definitions such as `type T = [T]`
remain recursive. The word `nonrec` is reserved in type patterns, including a `typfun`
parameter. If a program used `type nonrec = Int in (1 : nonrec)`, rename
the type, for example to `N`. The word can still name a value, module or field.

### Using constructors outside a module

```hazel
module Shape = { type T = + Circle(Int) + Dot } in
let s = Shape.Circle(1) in
let point : Shape.T = Dot in
case s
| Shape.Circle(n) => n
| Shape.Dot => 0
end
```

A module exports the constructors of each sum in its signature.
`Shape.Circle` constructs a value and also matches one in a pattern.
The expected type `Shape.T` tells Hazel where to find a bare `Dot`.
A local name for the sum, `type Figure = Shape.T`, also brings
both constructors into scope. A signature that hides `T` hides
its constructors too.

A second name for `Shape` has the same constructors, as does
a path to a result such as `make(A).Circle`. If two sums in the
signature declare `Circle`, the later declaration supplies it.
If a submodule also has that name, `Shape.Circle.code` follows
the submodule. On its own `Shape.Circle` is the constructor.

For a parameterized sum, the expected type can also supply the family
for an explicit type application when no polymorphic constructor of that
name is in scope. Both forms below give `Box(5)`.

```hazel
module M = { type Box(a) = + Box(a) } in
let x : M.Box(Int) = Box(5) in
let y : M.Box(Int) = Box@<Int>(5) in
(x, y)
```

## Signatures

The items of a signature are `let x : typ`, `type T`, `type T = typ` and
`module M : typ`. The latter accepts any type, including a signature.
The same scope rules apply as in a module. A value member without
an annotation has type `?`. A signature declares a name once. Values and modules
share their names, and types have names of their own.

A module that is checked against a signature has the members that the signature
declares:

- Each value has the declared type. A type member takes the declared number
  of parameters and agrees with its definition if the signature gives one.
  An error in a member is shown at its definition. Later members see the part
  that disagrees as unknown. If two definitions take different numbers of
  type arguments, Hazel still checks applications inside the module against
  the number of arguments in the local definition.
- A missing member is an error at the module.
- A hole that could still be a member, `?` or `let ? = 1`, stands in for the
  missing ones, so they are not reported.

### Hidden types

A declaration `type T` tells clients that the type exists. It gives the
module implementing the signature the choice of definition.
A computed signature hides the same types as the signature written out.
For example, if `type Box(s) = { type P = (a = s); module I : P..a }`,
then `Box({ type T })` hides `I.T` just as `{ type P = (a = { type T }); module I : { type T } }` does.

```
type Id = { type T; let make : Int -> T; let read : T -> Int } in
module A : Id = {
  type T = Int;
  let make(n) = n;
  let read(x) = x
} in
module B = A in
let key : B.T = A.make(7) in B.read(key)
```

This gives `7`. Inside `A` the checker knows the definition of `T` and
checks `make` and `read` with it. A client can pass `key` to `A.read` or
`B.read`. Writing `key + 1` is an error. The only name a client needs for
the type is the path `A.T` or its equivalent `B.T`. Writing `module B : Id = A`
in place of `module B = A` gives `B` its own hidden type. Then `A.make(7)`
cannot serve as a `B.T`, even if both implementations chose `Int`.

A signature may declare `type T(a)` and use it as `T(Int)`. Its module must
define a type taking one argument. If the signature also gives an equation
such as `type V = [T(Int)]`, clients can use `A.V` as `[A.T(Int)]`.
The signature alone cannot supply `T`, or any definition that depends on it.
Use `A.T` through a module instead of `Id..T` through a signature.

The owner must still be available when a client uses its type. If a local
module and one of its values leave a scope together, the value can use the
exported name, in either order. If only the value leaves, Hazel can show it
as the program result, but a later client needs the module too. Name a
computed module before selecting a member whose type depends on it.

If two implementations agree on the public operations and translate
hidden values consistently, a checked client gets the same public result
from either one **without unknown types or comparison through type
variables**. This excludes inferred unknowns as well as written `?`.
A cast through `?` can reveal or forge a representation. For example,
`((key : ?) : Int)` can give `7` in this implementation.

Hazel marks `key == A.make(7)` because the module hides the type of
`key`. The same rule applies to `!=` and to hidden types inside lists,
tuples, sums and modules. To compare keys, use an operation that the
module provides. Comparing through a type variable or `?`, including
with `mem` or `unique`, can still tell two hidden representations apart
([#3785](https://github.com/hazelgrove/hazel/issues/3785)).
Results and probes show the ordinary value of a hidden type.

### Type variables that a signature's line leaves free

A written type is quantified where its names are resolved, line by line, and
closed only after that (`ImplicitQuantification.resolve_written`, then
`TypeDecl.close`). So a name that a line of a signature quantifies is that
line's own binder, and closing never sees it as a free name:

```
module M : { let id : a -> a } = { let id = fun x -> x } in M.id@<Int>(1)
```

`M.id` has the type `poly a -> a -> a`. In a declaration or definition
`module N : S(a)`, an unbound `a` is an error. Write
`module N : poly a -> S(a)` to give `N` a type parameter.
A free name in a `type` line is
unbound too, and an item cannot name the type variables of its line (see *Implicit
quantification* in `parameterized-types.md`).

### Members a signature does not list

A module may have more members than the signature in two cases. The others are then
left out, values and types alike:

1. **A module that is written out**, wherever it is checked: nothing else can use
   them.
2. **Any module at which the signature is written**: `(m : S)`, `let a : S = m`,
   `module M : S = m`, the last two also as items.

```
let a : { let x : Int } = { let h = 1; let x = h } in a.x                 -- 1
let a : { let x : Int } = { let h = 1; let x = h } in a.h                 -- error: no member h
let f = fun (m : { let x : Int }) -> m.x in f({ let h = 1; let x = h })   -- 1
let m = { let h = 1; let x = 2 } in (m : { let x : Int }).x               -- 2
let m = { let h = 1; let x = 2 } in
let f = fun (m : { let x : Int }) -> m.x in f(m)                          -- error at m
```

Everywhere else the members are exactly the signature's. There is no subtyping, so
no member is dropped unseen: the error says to write the signature at the module.

- The module's own body can use a member that is left out, and errors in it still
  show. The type of a member that is kept may mention a type that is left out.
- Signatures inside `S` do the same for the modules inside `m`, but not through a
  tuple, a list or a recursive type.
- A module inside one that is written out may have a wider signature of its own, as
  `I` in `f({ module I : { let h : Int; let x : Int } = m; let y = I.h })`. The items
  after it can use all its members, and the signature that is expected of the module
  around it leaves out the others. It does not matter where that signature is written.
- Nothing is said of the members that are kept: a hole in a module that is one of
  them may still become any member of it, as before.
- The signature is written at the expression itself, through parentheses only. In
  `let a : S = if c then m else n`, `let a : S = (let k = 1 in m)` and
  `let (a : S, b) = (m, 1)` it is not written at `m`: write `(m : S)` there.
- A hole item in the signature could declare any member, so with one all are kept.

## Paths

`m.x` is a value member. `m.T` is a type member of the module that `m` holds.
The variable can be a function parameter, as in the second example.

```
module M = { module P = { type S = Int } } in let x : M.P.S = 5 in x
fun (c : { type T = Int; let start : T }) -> (c.start : c.T)
type S = { type T = Int } in let x : S..T = 1 in x
```

In a type, `.` takes a member of a module. `..` takes an entry of a type.
For example, `alice.age` is a value and `Person..age` is its type.
Use `m.T` for the type member of a module `m` with signature `S`. If `S` gives
a concrete definition for `T`, `S..T` also gives that definition. A module
member in a signature has its signature as its type, so `S..P..T` reads the
definition in the signature of `P`.

A module and a type can have the same name. Each dot decides which to take,
even if their order changes. Here `M.T` is the tuple type and `M.T.a` is `Bool`.

```
module M = { type T = (a = Int); module T = { type a = Bool } } in
let x : M.T..a = 1 in let y : M.T.a = true in (x, y)
```

For `module M = { type T = Bool; let x : T = true }`, Hazel shows `M.x`
with type `M.T`. When a name goes out of scope, Hazel uses a surviving name
or expands a visible definition. For example, in a context containing
`type T = Bool`, Hazel shows `{ let x : T; type T = Int }` as
`{ let x : Bool; type T = Int }`. Hidden definitions are never expanded
for a client.

### Second names

`module N = M` and `let n = M` make no new module but a second name for `M`:
`N.T` and `M.T` are one type. So do a path (`module N = M.P`), parentheses, the end
of a block, the parts of a tuple, and the pattern of a `case`. A type that leaves the
scope of `N` is shown by a name of the module that is still there, `M.T`.

A signature that hides a type gives its module a fresh identity. A view that
keeps every type it declares visible can preserve an existing identity.
Binding the result of a choice such as an `if`, a `case` or a list lookup
gives that result a name.

### Parameters on a definition

Write the arguments on the name, in the order a caller supplies them.
Both `let` and `module` take type parameters in `@<…>` and value
parameters in parentheses, including on items of another module.

```hazel
type Source(a) = { let value : a } in
module Twice(X : Source(a)) = { let pair = (X.value, X.value) } in
module One = { let value = 1 } in
Twice@<Int>(One).pair
```

The result is `(1, 1)`. A module function quantifies the same names as a
`let`, including when it is a member. Here `Source(a)` supplies the first use
of `a`, so the definition means `module Twice@<a>(X : Source(a)) = …`.
Each group supplies one `typfun` or `fun`.
A capitalized name such as `X` binds a parameter on a `module` header.
In an ordinary `fun` pattern a capitalized name means a constructor,
so use a lowercase name for the same binding when expanding the definition.

```hazel
type Source(a) = { let value : a } in
module Twice = typfun a -> fun (x : Source(a)) -> { let pair = (x.value, x.value) } in
module One = { let value = 1 } in
Twice@<Int>(One).pair
```

A type after the last parameter describes the result. For example,
`module Copy(X : S) : S = X` means
`module Copy = fun (x : S) -> (x : S)`. In a signature, declare
the whole type of the member, as in `{ module Copy : S -> S }`.

### Calls in paths

A function can return a module. When the function and argument both have
stable names, a call such as `tickets(Red)` is itself a path. You can use
`tickets(Red).T` in a type without running the function.

```
type Desk = { let start : Int } in
module Red = { let start = 1 } in
module Blue = { let start = 1 } in
let tickets : Desk -> { type T; let issue : T; let number : T -> Int } =
  fun d -> { type T = Int; let issue = d.start; let number = fun n -> n } in
module Alias = Red in
let r = tickets(Alias) in
let t : tickets(Red).T = r.issue in
tickets(Red).number(t)
```

This gives `1`. Change the last line to `tickets(Blue).number(t)` and the
checker marks `t`. A ticket from Red belongs to Red even though the desks
start at the same number. A second name for `tickets` works too. If the
function has type parameters, the type arguments also count. For instance,
when `type N = Int`, `make@<N>(Red).T` and `make@<Int>(Alias).T` agree.

Hazel compares the arguments of a module function **after label inference**.
It compares the labels and paths in order, whether the tuple is written in
the call or named first. For example, suppose `f` returns a module with
signature `{ type T; let x : T }`.

- With parameter type `(a=Int, b=Int)`, both `f(a=1, 2)` and `f(b=2, 1)`
  pass `(a=1, b=2)`. So `f(b=2, 1).x` has type `f(a=1, 2).T`.
- With parameter type `?`, Hazel infers no labels. The two tuples differ
  and that use of `x` is an error. An unlabeled entry stays positional.
  A hole in a label, as in `?=1`, can still stand for any label.

To tell which module an expression stands for, Hazel follows names through
`let`, looks inside known tuples and modules, and uses what all branches
agree on. It never runs a function or chooses a branch of an `if` to decide.

A path may contain further calls, selections from modules and constants.
A signature view such as `(Big : Desk)` can explicitly drop extra members.
A computed argument, including a choice between desks, needs a name first.
For example, use `let desk = if b then Red else Blue in` and then
`tickets(desk).T`. You can also name the whole result once and use its
members through that name.

## Running

A module runs item by item and stays a module: `{ let x = 1 + 1 }` becomes
`{ let x = 2 }`. Its type items stay with it. A cast to a signature keeps the
members the signature declares, each cast to its declared type. A cast to an unknown definition preserves information. For example,
`type T = Int` at `type T = ?` stays `Int`, and a later cast to `type T = Bool`
is stuck. At `type T` the module instead publishes `type T = ?` on the page.
Its values keep their ordinary representations.

`==` and `!=` compare the values of members by name. The modules must have the
same type members with consistent definitions. If `?` hid a missing member or
a conflicting definition, the comparison waits. A hidden type or a function
in a value member makes comparison an error. A manifest type declaration
alone can mention a function, but it cannot expose a hidden representation
to comparison.

### Modules with holes

The hole law applies **after label inference**. Filling a hole cannot
remove an error. Making a hole in a correct program adds no error. Filling the parameter type in the example above makes
Hazel infer labels, so it gives a different program. To see the rule at
work, write `f(a=1, b=2)` in both calls before replacing the type by `?`.

A hole item may still become an item of any name and type, and so may a hole that
an item binds, as in `let ? = 1`. So where a module goes through `?`, a cast or a
selection **waits as long as an item in the hole's place would give another
result**:

```
(({ let x = 1; ? } : ?) : { let x : Int }).x   -- waits: a later x would win
(({ ?; let x = 1 } : ?) : { let x : Int }).x   -- 1
let m : { let x : Int } = { let x = 1; ? } in m.x   -- 1: nothing goes through ?
```

A `let` or `module` item that binds a hole evaluates its definition, then
waits because the pattern might fail to match. The items after it wait too.
Earlier values are still available unless a later item binds the same name.
A selection checks the signature and casts the selected value as usual.

```
let m : { let x : Int } = { let x = 1; let ? = 0 } in m.x   -- 1
let m : { let x : Int } = { let ? = 0; let x = 1 } in m.x   -- waits
({ let x = 1; let ? = 0 } : ?).x                           -- waits
```

In the last program the module goes through `?`, so the unfinished pattern
might itself bind `x`. A type declaration such as `type ? = Int` can never
bind a value.

A hole can supply a missing type member. If the signature gives only part of
its definition, a cast that asks for more has to wait. For example, in
`let m : { type T = ?; let x : Int } = { ?; let x = 1 } in m.x` the answer
is 1. Replacing `m.x` with `((m : ?) : { type T = Int; let x : Int }).x` waits
because the missing definition could be `type T = Bool`.

With no hole in the module, these checks never make it wait. At a concrete
signature, checking the members never has to wait for a whole item hole.
A pattern still has to match before its bindings become available.

The types show which modules go through `?`, and nothing is recorded at run time.
So there are limits: these go through and do not wait, and filling the hole can
change the result.

- A module that a type variable stands for:
  `(typfun a -> fun (x : a) -> (x : ?))@<M>(m)`.
- A module deeper in a recursive type than its definition shows.
- A module in a type whose entries are not lined up yet, as a label is a hole.
- A hole in a signature that a sum type names, for a value that does not use it:
  with `type S = + A({ let x : Int; ? }) + B`, `B` goes through at any sum that has
  a `B` and an `A` of a module with an `x`.

## Not yet supported

- **Implicit recursion for modules.** Only functions recur automatically, so
  use an explicit `fix (m : S) -> ...` for a recursive module or
  `fix (a : A, b : B) -> (..., ...)` for a pair that call each other.
- `open` and `include` (issues #2260, #2261).

## For developers

Two rules hold across the code:

- **In a signature that has been read, an item names a sibling by where it
  is**, not by its name (`Grammar.member_ref`). So a signature can be copied, compared
  and substituted into, and no name is captured. `Sig.t` is `Open` as written and
  `Closed` once read; `ClosedSig.t` is abstract, and everything that needs a member's
  type goes through `Typ.sig_members` or `Typ.resolved_items`. An open signature there
  raises `Sig.OpenSignature`: it is a bug where the type was read, not a user's error.
- **A label is not a binder.** Substitution may rename what an item binds, and the
  member keeps its label (`ModRenamed` in `Grammar.re`).

In both modules and signatures, a missing operator (`mod_gap` in
`Skel`) binds more tightly than a semicolon (`mod_seq`).
`MakeTerm.item_body` groups operands of the definition's sort on the
same line. In `{ let x = 1 2; let y = 3 }` the gap belongs to the
definition of `x`. In `{ let x = 10 let y = 3 }`, completion recognizes
both definitions and keeps the missing separator visible as a gap.
`CanonicalCompletion.module_items` recognizes the openers and
`CompositionGo.normalize_runs` handles whitespace between items.

`TypeDecl` uses `Question.groups` to read mutually dependent equations together.
Each group has one closed signature. A local type is a projection of it,
so `Definition` can follow sibling references on demand and detect a cycle
at the head. The exported signature keeps the individual equations.
`Sig.read_in_order` leaves a recursive selection folded on a repeated lookup.

Start with `Sig.re` for the members of a signature. `TypeDecl.close` reads a written
one, and `Typ.path_sig` follows a path. The checker's cases are `Module`, `ModuleExp`
and `Dot` in `Statics.re`, with `ModuleHelpers.re` for a module against a signature. A
module runs in the `Module` case of `Transition.re`, and is cast by `seal` in
`Ascriptions.re`; which modules go through `?` is decided in `StaticsBase.at_unknown`.
What a type is called where it is shown is `Naming.called_here`. Which module a
variable is a second name for is noted by `ModuleNames.note` (`Ctx.var_entry`'s
`stands_for`), and `Typ.canonical_path` reads a path through it.
`Typ.resolve_vars` records a value application in a module path as
`Path(Call(...))`. Type functions still use `TypParamAp`.
`ModuleHelpers.as_expression` passes the call to ordinary expression
checking with its original occurrence IDs. Reduction follows the declared
arrow and any explicit type arguments. `Typ.same_path` compares the binding
sites of the values and checks type arguments for equality.

`Sig.TypeAbstract` records a label and its parameters. `Typ.read_items`
keeps references to hidden members relative until it can open them at a
module path. `ModuleHelpers.realized` checks equations at the implementation's
definitions. `Typ.erase_hidden` removes selections from executable types.
`Ascriptions.seal` checks private definitions and publishes the visible
equations. `Test_ModuleNameLaws.Abstract` exercises all four stages.
