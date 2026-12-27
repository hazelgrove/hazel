# Modules in Hazel

A module is a value. Write its items in curly braces. In a type, curly
braces describe the module's **signature**. This program returns `1`.

```
let m : { type T = Int; let x : T } = { type T = Int; let x = 1 } in m.x
```

A module defines its type members. A signature can hide a definition by writing
`type T` or `type T(a)`. Writing `type T = ?` leaves a hole in the definition.

A signature and a labeled tuple type are distinct. For example,
`{ let x : Int }` and `(x=Int)` are inconsistent. The **Modules** and
**Module Signatures** reference slides illustrate both.

## Modules

```
{ let x = 1; let y = true }            -- two members
{ type T = Int; let x : T = 5 }        -- a type member
{ let m = { let x = 1 }; let y = m.x } -- a module inside a module
{ let a = 1; test a == 1 end }         -- an expression, for its effect
{}                                     -- the empty module
```

A module accepts these items.

- `let pat = exp`. Each variable of the pattern is a member. Prefix the item
  with `private` to keep these names local.
- `type T = typ`. A type member may have parameters. For example,
  in module `M`, write `type Box(a) = (a, a)` and use `M.Box(Int)`. See
  [Parameterized types](parameterized-types.md).
- `readonly type T = + C(Int)` gives clients a pattern for reading a value.
- `module M = exp`, which is `let M = exp` for a name that may be capitalized. A
  `let` cannot bind such a name, as it is read as a constructor. The same form
  binds a module in a program, as in `module M : { let x : Int } = { let x = 42 } in M.x`.
- An expression, which runs for its effects and adds no member.

Each item sees the bindings before it. When several items bind the same
name, the last one supplies the member. Items between them see the earlier
binding.

### Parameters on definitions

Write type parameters in `@<…>` and value parameters in parentheses after
the name. Both `module` and `let` accept successive groups. The order is
the order of application. A type after the last group describes the result.

```
type Source(a) = { let value : a } in
module Twice@<a>(X : Source(a)) = { let pair = (X.value, X.value) } in
let first@<a>(x : a)(y : a) : a = x in
module One = { let value = 1 } in
let (x, y) = Twice@<Int>(One).pair in
first@<Int>(x)(y)
```

This returns `1`. A module parameter such as `X` binds a name even when
capitalized. The definition of `first` means
`let first = typfun a -> fun (x : a) ->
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

A signature can say `readonly` even when the module defines an ordinary
sum. If the signature simply says `type T`, clients lose the patterns too.
A signature cannot expose a readonly declaration as an ordinary sum.

Readonly types have the identity of hidden types. A second name for the
same module works with the original values. A separate module with the
same constructors has its own type. A pattern gets its constructors from
the type of the value it matches, including the parameters of a type such
as `readonly type T(a) = + Box(a, Int)`. Recursive parts keep the module
path. A visible member such as `type Pair = (T, Int)` also keeps the
identity of `T`. Hazel checks that patterns cover every constructor.
You can compare two counts or two modules that contain only comparable
values. A constructor that carries a function rules out equality for the
sum and for any module with a value of that type. Stepping and probing
show the values inside the module too. Try the **Readonly Types** reference slide.

## Signatures

A signature can contain `let x : typ`, `type T`, `type T = typ`,
`readonly type T = + C(Int)` and `module M : signature`. An item may mention
the types and modules before it. A value member without a type has type
`?`. A signature declares each name once. Values and modules share a
namespace. Types have a namespace of their own.

When Hazel checks a module against a signature, each value must have the
declared type and each visible type definition must agree. If the module
and signature disagree about a type, Hazel marks its definition. It also
marks a later member if it fits neither interpretation. A missing member
is an error at the module. A hole that could still bind a member, such as
`?` or `let ? = 1`, stands in for the missing members.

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

If a module literal has extra members, the signature leaves them out.
This works wherever you write the literal, including in a function call.
For an existing module, write the signature at the module to leave out
members. Use `(m : S)`, `let a : S = m` or `module M : S = m`. The last two
also work inside a module.

```
let a : { let x : Int } = { let h = 1; let x = h } in a.x                 -- 1
let a : { let x : Int } = { let h = 1; let x = h } in a.h                 -- error: no member h
let f = fun (m : { let x : Int }) -> m.x in f({ let h = 1; let x = h })   -- 1
let m = { let h = 1; let x = 2 } in (m : { let x : Int }).x               -- 2
let m = { let h = 1; let x = 2 } in
let f = fun (m : { let x : Int }) -> m.x in f(m)                          -- error at m
```

In the last example, `m` has an extra member. Use `f((m : { let x : Int }))`
to pass a narrower view of `m`. Elsewhere, too, module types must agree on
the set of members.

The module body can use all its members. Hazel checks even the ones that
a signature leaves out. A public member's type can mention one of those
types. A nested signature can narrow a nested module, even if that module
has a wider signature inside the body. Narrowing stops at a tuple, a list
or a recursive type. A hole item in the signature can still declare any
member, so the module keeps them all.

An annotation on a larger expression applies to that expression. In
`let a : S = if c then m else n`, `let a : S = (let k = 1 in m)` and
`let (a : S, b) = (m, 1)`, write `(m : S)` at the use of `m` to narrow it.
Parentheses alone preserve the annotation.

## Paths

`m.x` selects a value. `M.T` selects a type. A module name in a type path
can come from a binding or a function parameter. A signature name can
also start a path to a visible definition.

```
module M = { module P = { type S = Int } } in let x : M.P.S = 5 in x
fun (c : { type T = Int; let start : T }) -> (c.start : c.T)
type S = { type T = Int } in let x : S.T = 1 in x
```

A type and a value can share a name. A path starts at the more recent
binding that supports the operation. For example, after `type s(a) =
{ type T = a } in let s = 1 in`, the path `s(Int).T` still uses the type
function. After the first name, a selection through a module takes
precedence over a type with the same name.

Hazel uses paths to show member types. After
`module M = { type T = Bool; let x : T = true }`, `M.x` has type `M.T`. Where the
scope of `M` ends, or of a type alias a path starts at, the path is replaced by
what it stands for, so a type never names what is not in scope. A name is shown
only where it can be read as the type: beside `type T = Bool`,
`{ let x : T; type T = Int }` is shown as `{ let x : Bool; type T = Int }`.

### Second names

`module N = M` and `let n = M` give `M` another name. The types `N.T`, `n.T`
and `M.T` agree. A path (`module N = M.P`), parentheses, the end of a
block, the parts of a tuple and the pattern of a `case` all preserve
identity too. When `N` goes out of scope, Hazel shows `N.T` as `M.T`
if `M` is still in scope.

A written signature can leave out members and keep the same path. If it hides
a type, even in a nested module, the resulting view has a fresh identity.
Bind that view to a name before using its hidden type in a path.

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
through aliases. Even a type argument unused in the body is part of the
call. A hole in that position agrees only with another hole.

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

A module runs its items in order. For example, `{ let x = 1 + 1 }` becomes
`{ let x = 2 }`. Type items stay in the result. A cast to a signature keeps
the declared members and casts each to its declared type. Functions keep
the environment they captured, including private helpers.

A cast preserves what the value knows of its types. Casting a member
`type T = Int` to `type T = ?` keeps `Int`. A later cast to `type T = Bool`
gets stuck. The stepper shows casts on individual parts. Evaluation can
skip a cast when the value already has the requested type.

`==` compares the public values of two modules member by member. A
function in a public value rules out equality. A fully hidden type also
rules it out when the signature gives no way to check the representation
of a public value. A private helper does not take part in the comparison.

### Modules with holes

A hole item may still become an item of any name and type, and so may a hole that
an item binds, as in `let ? = 1`. When a module goes through `?`, a cast or a
selection **waits as long as filling the hole could change the result**.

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

The types show which modules go through `?`, and nothing is recorded at run time.
In the following cases the value goes through `?` without waiting, even
though filling the hole could change the result.

- A module that a type variable stands for:
  `(typfun a -> fun (x : a) -> (x : ?))@<M>(m)`.
- A module deeper in a recursive type than its definition shows.
- A module in a type whose entries are not lined up yet, as a label is a hole.
- A hole in a signature that a sum type names, for a value that does not use it:
  with `type S = + A({ let x : Int; ? }) + B`, `B` goes through at any sum that has
  a `B` and an `A` of a module with an `x`.

### Free type variables in a signature

Hazel resolves names one item at a time. In a signature, each `let` item
can introduce its own type variables. In this example `a` belongs to the
declaration of `id`.

```
module M : { let id : a -> a } = { let id = fun x -> x } in M.id@<Int>(1)
```

`M.id` has the type `poly a -> a -> a`. A `module` or `type` item needs
explicit binders. In `module N : S(a)`, `a` must already be in scope. For a
polymorphic module, write `module N : poly a -> S(a)`. See *Implicit
quantification* in [Parameterized types](parameterized-types.md).

## Not yet supported

- `open` and `include` (issues #2260, #2261).

## For developers

Two rules govern how Hazel records names.

- **A reference to an earlier signature member records its position**
  (`Grammar.member_ref`). Copying, comparing and substituting into a
  signature avoid name capture. After `ImplicitQuantification.resolve_written`,
  `TypeDecl.close` converts an `Open` signature to a `Closed` one.
  `ClosedSig.t` is abstract. Look up member types with `Typ.sig_members` or
  `Typ.resolved_items`. A `Sig.OpenSignature` exception here means the code
  that read the type missed a signature.
- **A label stays fixed.** Substitution may rename what an item binds, and the
  member keeps its label (`ModRenamed` in `Grammar.re`).

A readonly member carries its sum on `Sig.Hidden`. The pattern checker,
coverage and completion use `Typ.pattern_head` to open the sum while
keeping recursive occurrences tied to the module path. Ordinary type
comparison keeps that path abstract. A closed signature remembers omitted
private names for diagnostics only.

In a module, a missing operator binds more tightly than a semicolon
(`mod_gap` in `Skel`). `MakeTerm.module_body` groups adjacent operands of the
definition's sort back into its body. In `{ let x = 1 2; let y = 3 }` the gap
belongs to the definition of `x`. In a signature a gap has the precedence of
a semicolon (`mod_seq`). If the next operand starts a definition that
would need an `in`, `CanonicalCompletion.module_items` first reads its opener
as a module item. This keeps both definitions in `{ let x = 10 let y = 3 }`.
The modifier stays with its declaration. In `{ private let x = 1 private let y = 2 }`
both bindings are private.

Start with `Sig.re` for the members of a signature. `TypeDecl.close` reads a written
one, and `Typ.path_sig` follows a path. The checker's cases are `Module`, `ModuleExp`
and `Dot` in `Statics.re`, with `ModuleHelpers.re` for a module against a signature. A
module runs in the `Module` case of `Transition.re`, and is cast by `seal` in
`Ascriptions.re`. `StaticsBase.at_unknown` decides which modules go through
`?`. `Naming.called_here` chooses the displayed name of a type.
`ModuleNames.note` records the original module of an alias in
`Ctx.var_entry`'s `stands_for` field. `Typ.canonical_path` follows these aliases.

`SugaredLet.desugar` expands parameter groups into ordinary functions.
`FunctionSugar` records the source binders for the editor. The printer uses
the same precedence rules for items and for expressions inside them.
When changing an item form, check the Menhir and editor readings as well
as the printed text, especially at semicolons and type arguments.
