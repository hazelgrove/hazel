# Hazel Module System

A module is a value, written as items in curly braces. Its type is a
**signature**, written the same way in type position:

```
let m : { type T = Int; let x : T } = { type T = Int; let x = 1 } in m.x
```

A module defines its type members. A signature can hide a definition by writing
`type T` or `type T(a)`. Writing `type T = ?` leaves a hole in the definition.

A signature is not a labeled tuple type: `{ let x : Int }` and `(x=Int)` are
inconsistent with each other. The reference slides `modules.hz` and
`module-signatures.hz` in `hazel-programs/docs/reference/` show both to users.

## Modules

```
{ let x = 1; let y = true }            -- two members
{ type T = Int; let x : T = 5 }        -- a type member
{ let m = { let x = 1 }; let y = m.x } -- a module inside a module
{ let a = 1; test a == 1 end }         -- an expression, for its effect
{}                                     -- the empty module
```

An item is one of:

- `let pat = exp`. Each variable of the pattern is a member. Prefix the item
  with `private` to keep these names local.
- `type T = typ`. A type member may have parameters: `type Box(a) = (a, a)` is
  used as `M.Box(Int)` (`docs/parameterized-types.md`).
- `readonly type T = + C(Int)` gives clients a pattern for reading a value.
- `module M = exp`, which is `let M = exp` for a name that may be capitalized. A
  `let` cannot bind such a name, as it is read as a constructor. The same form
  binds a module in a program: `module M : { let x : Int } = { let x = 42 } in M.x`.
- `theorem p = true` exports a proof, declared as `let p : proof_of true end`.
  The proposition must have type Bool. It is recorded without running it.
- `use Float` sets the number mode for the following items. As in an
  expression, a later `use` can change it again.
- `hide e`, `eval e`, `pause e` and `debug e` filter steps in the following
  items. The filter and any number mode end at the closing brace.
- An expression, which is run and is no member.

An item sees the items before it. Where several bind one name the last is the
member, and the items between them see the earlier one.

### Parameters on definitions

Write type parameters in `@<…>` and value parameters in parentheses after
the name. Both `module` and `let` accept successive groups. The order is
the order of application. A type after the last group describes the result.

```
type Source(a) = { let value : a } in
module Twice@<a>(X : Source(a)) = { let pair = (X.value, X.value) } in
let first@<a>(x : a)(y : a) : a = x in
module One = { let value = 1 } in
Twice@<Int>(One).pair
```

A module parameter such as `X` binds a name even when capitalized.
The definition of `first` means `let first = typfun a -> fun (x : a) ->
fun (y : a) -> (x : a)`. A signature declares the whole type with
`poly` and arrows, as in `let first : poly a -> a -> a -> a`.

### Readonly sums and private values

A module can let its clients inspect a value while controlling how they
construct it. Here every count starts at zero or above.

```
module Count = {
  readonly type T = + Count(Int);
  private let floor = 0;
  let make(n : Int) : T = Count(if n < floor then floor else n)
} in
case Count.make(3) | Count(n) => n end
```

The pattern reads the integer and the program gives `3`. Try `Count.make(-1)`
to see the lower bound. In the body, `Count(3)` constructs a value. Outside,
use `Count.make(3)` to create one. A matching constructor in an ordinary type
you declare yourself remains available in expressions.

The inferred signature is
`{ readonly type T = + Count(Int); let make : Int -> T }`. A private let
is in scope for the following items. Clients cannot select `Count.floor`.
Only `let` can be private. A signature cannot declare a private value.
When a public value needs a type from a private module, export that
module too so that clients have a name for the type.

A written signature can supply the `readonly` even when the module
defines an ordinary sum.
If the signature simply says `type T`, clients lose the patterns too.
A signature cannot expose a readonly declaration as an ordinary sum.

Readonly types have the identity of hidden types. A second name of the
same module works with the original values. A separate module with the
same constructors has its own type. A pattern gets its constructors from
the type of the value it matches, including the parameters of a type such
as `readonly type T(a) = + Box(a, Int)`. Recursive parts keep the module
path. Coverage checks and equality work on these values. Stepping and
probing show the values inside the module too. Try the **Readonly Types**
reference slide.

## Signatures

The items of a signature are `let x : typ`, `type T`, `type T = typ`,
`readonly type T = + C(Int)` and `module M : signature`. An item may mention the types and modules before it. A
value member without a type has type `?`. A signature declares a name once; values and
modules share their names, and types have names of their own.

A module that is checked against a signature has the members that the signature
declares:

- Each value has the declared type, and each visible definition must agree.
  An error in a member is shown at its definition. The type of a member that
  differs is unknown to the members after it, so none is marked for the same error.
- A missing member is an error at the module.
- A hole that could still be a member, `?` or `let ? = 1`, stands in for the
  missing ones, so they are not reported.

### Hidden types

A signature can promise a type and the operations on it while leaving the
implementation free to choose a representation.

```
type Counter = { type T; let start : T; let next : T -> T; let read : T -> Int } in
module A : Counter = {
  type T = Int;
  let start = 0;
  let next(n) = n + 1;
  let read(n) = n
} in
module B = A in
B.read(A.next(B.start))
```

Inside `A`, `next` can add one because `T` is `Int`. Outside, `A.start` has type
`A.T`. You can call `A.next` on it. Adding one, passing `1` to `A.read`, and
comparing two values of type `A.T` with `==` are errors. Results, steps and
probes still show the values.

`B.T` and `A.T` are the same type. So is `P.Inner.T` after
`module P = { module Inner = A }`. Writing `module B : Counter = A` gives
`B` a fresh hidden type. A list or a conditional can contain either module.
Give a computed module a name before using its hidden type. For example,
`let m = if c then A else B in m.read(m.start)` uses `m.T` for both operations.

A hidden type belongs to the module that supplies it. `Counter.T` has no
definition to select. To return a value of a local hidden type, return a
module that includes the defining module and the value. A program can show
a final result of a hidden type directly. A function cannot yet use a
module parameter's hidden type in its result or another parameter.

Two views can operate on the same private values. For example, after
defining `A` above, use its type as a parameter of both signatures.

```
type Reader(t) = { let read : t -> Int } in
type Stepper(t) = { let next : t -> t } in
module Read : Reader(A.T) = A in
module Step : Stepper(A.T) = A in
Read.read(Step.next(A.start))
```

A view can also declare `type T = A.T`. Both approaches keep the choice of
`Int` private. Try the examples on the **Hidden Types** reference slide.

### Members a signature does not list

A module may have more members than the signature in two cases. The others are then
left out, values and types alike:

1. **A module that is written out**, including a direct function argument.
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

`m.x` is a value member. `M.T` is a type member of the module that the variable
`M` holds, whatever binds it, also a function's parameter:

```
module M = { module P = { type S = Int } } in let x : M.P.S = 5 in x
fun (c : { type T = Int; let start : T }) -> (c.start : c.T)
type S = { type T = Int } in let x : S.T = 1 in x
```

A type and a value of one name do not hide each other. A path starts at the later
of the two that has members, which is decided where the names are bound and not
again where the type is shown. After its first name a path takes the module of a
name, and the type if there is none.

A member's type is shown by the path: after
`module M = { type T = Bool; let x : T = true }`, `M.x` has type `M.T`. Where the
scope of `M` ends, or of a type alias a path starts at, the path is replaced by
what it stands for, so a type never names what is not in scope. A name is shown
only where it can be read as the type: beside `type T = Bool`,
`{ let x : T; type T = Int }` is shown as `{ let x : Bool; type T = Int }`.

### Second names

`module N = M` and `let n = M` make no new module but a second name for `M`:
`N.T` and `M.T` are one type. So do a path (`module N = M.P`), parentheses, the end
of a block, the parts of a tuple, and the pattern of a `case`. A type that leaves the
scope of `N` is shown by a name of the module that is still there, `M.T`.

A written signature can leave out members and keep the same path. If it hides
a type with `type T;`, it gives the module a fresh identity. Bind that module
to a name to use its hidden type.

### Calls in paths

An ordinary function can make a module with a hidden type. You can name that
type by the call itself. This program returns `"Ada"`.

```
type Ticket(a) = { type T; let issue : a -> T; let read : T -> a } in
type Desk = { let id : Int } in
module Red = { let id = 1 } in
module Blue = { let id = 1 } in
let make@<a>(d : Desk) : Ticket(a) = {
  type T = (Int, a);
  let issue = fun x -> (d.id, x);
  let read = fun (_, x) -> x
} in
let r = make@<String>(Red) in
let t : make@<String>(Red).T = r.issue("Ada") in
r.read(t)
```

Change just the annotation to `make@<String>(Blue).T` and the ticket no
longer fits. Even with the same members, Blue and Red are different modules.
A second name for Red, for `make`, or for a constant argument preserves the
type. So does `(Red : Desk)`. Type arguments compare as types, including
through aliases. A hole in that position agrees only with another hole.

Checking a path never runs a call. A path can contain names, constants,
member selections, type arguments and calls on paths. For a computation
such as `f(1 + 1)`, write `let m = f(1 + 1) in ...` and use `m.T`. A
polymorphic module can also be used directly, as in `m@<Int>.Inner.T`.

A function type cannot name a value parameter. To return a hidden value,
give its type a parameter of its own. In the example above replace the last
line with this code to get another ticket of type `r.T`.

```
type With(a, t) = { type T = t; let issue : a -> T; let read : T -> a } in
let issue : poly a, t -> With(a, t) -> a -> t =
  typfun a, t -> fun m -> fun x -> m.issue(x) in
issue@<String, r.T>(r)("Grace")
```

## Running

A module runs item by item and stays a module: `{ let x = 1 + 1 }` becomes
`{ let x = 2 }`. Its type items stay with it. A cast to a signature keeps the
members the signature declares, each cast to its declared type. A cast makes a
value forget nothing it knows of its types: `type T = Int` at `type T = ?` stays
`Int`, and a cast to `type T = Bool` is stuck from then on.

`==` compares modules member by member. It is an error if a member has a function
in it.

### Modules with holes

A hole item may still become an item of any name and type, and so may a hole that
an item binds, as in `let ? = 1`. So where a module goes through `?`, a cast or a
selection **waits as long as an item in the hole's place would give another
result**:

```
(({ let x = 1; ? } : ?) : { let x : Int }).x   -- waits: a later x would win
(({ ?; let x = 1 } : ?) : { let x : Int }).x   -- 1
let m : { let x : Int } = { let x = 1; ? } in m.x   -- 1: nothing goes through ?
```

A `let` or `module` item that binds a hole does not run, as its value may not match,
and the items after it wait for it, as after `let ? = 0 in`. So the second program
above waits with `let ? = 0` in the place of its `?`, but not with `type ? = Int`.

A module without a hole never waits, and neither does one that goes where the type
has no `?`, whatever else in it is `?`.

### Type variables that a signature's line leaves free

A written type is quantified where its names are resolved, line by line, and
closed only after that (`ImplicitQuantification.resolve_written`, then
`TypeDecl.close`). So a name that a line of a signature quantifies is that
line's own binder, and closing never sees it as a free name:

```
module M : { let id : a -> a } = { let id = fun x -> x } in M.id@<Int>(1)
```

`M.id` has the type `poly a -> a -> a`. A `module` quantifies nothing, neither
an item nor a line `module N : S(a)`: there `a` is not found, and a polymorphic
module is written `module N : poly a -> S(a)`. A free name in a `type` line is
unbound too, and an item cannot name the type variables of its line (see *Implicit
quantification* in `parameterized-types.md`).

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

- `open` and `include` (issues #2260, #2261).

## For developers

Two rules hold across the code:

- **In a signature that has been read, an item names an earlier member by where it
  is**, not by its name (`Grammar.member_ref`). So a signature can be copied, compared
  and substituted into, and no name is captured. `Sig.t` is `Open` as written and
  `Closed` once read; `ClosedSig.t` is abstract, and everything that needs a member's
  type goes through `Typ.sig_members` or `Typ.resolved_items`. An open signature there
  raises `Sig.OpenSignature`: it is a bug where the type was read, not a user's error.
- **A label is not a binder.** Substitution may rename what an item binds, and the
  member keeps its label (`ModRenamed` in `Grammar.re`).

A readonly member carries its sum on `Sig.Hidden`. The pattern checker,
coverage and completion use `Typ.pattern_head` to open the sum while
keeping recursive occurrences tied to the module path. Ordinary type
comparison keeps that path abstract. A closed signature remembers omitted
private names for diagnostics only.

Start with `Sig.re` for the members of a signature. `TypeDecl.close` reads a written
one, and `Typ.path_sig` follows a path. The checker's cases are `Module`, `ModuleExp`
and `Dot` in `Statics.re`, with `ModuleHelpers.re` for a module against a signature. A
module runs in the `Module` case of `Transition.re`, and is cast by `seal` in
`Ascriptions.re`; which modules go through `?` is decided in `StaticsBase.at_unknown`.
What a type is called where it is shown is `Naming.called_here`. Which module a
variable is a second name for is noted by `ModuleNames.note` (`Ctx.var_entry`'s
`stands_for`), and `Typ.canonical_path` reads a path through it.
