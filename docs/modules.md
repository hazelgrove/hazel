# Hazel Module System

A module is a value, written as items in curly braces. Its type is a
**signature**, written the same way in type position:

```
let m : { type T = Int; let x : T } = { type T = Int; let x = 1 } in m.x
```

A type member is always written with a definition: `type T` alone is not a form, and in `type T = ?` the member is the unknown type.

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

- `let pat = exp`. Each variable of the pattern is a member.
- `type T = typ`. A type member may have parameters: `type Box(a) = (a, a)` is
  used as `M.Box(Int)` (`docs/parameterized-types.md`).
- `module M = exp`, which is `let M = exp` for a name that may be capitalized. A
  `let` cannot bind such a name, as it is read as a constructor. The same form
  binds a module in a program: `module M : { let x : Int } = { let x = 42 } in M.x`.
- An expression, which is run and is no member.

A value sees the items before it. Where several bind one name the last is the
member, and the items between them see the earlier one.

### Types that refer to each other

The type definitions of a module or signature see each other, in either order.

```
module M = {
  type Tree = + Node(Int, Forest);
  type Forest = + Nil + Cons(Tree, Forest)
} in
let leaf : M.Tree = Node(1, Nil) in
case leaf | Node(n, _) => n end
```

This returns `1`. The two types mean the same as the two entries in one
recursive tuple.

```
type Both = (tree = + Node(Int, Both.forest),
             forest = + Nil + Cons(Both.tree, Both.forest)) in ...
```

A cycle must reveal a type constructor. For example, `type A = B; type B = [A]`
works because following the definitions reaches a list. `type A = B; type B = A`
gets one error. A module inside a module has its own group. Values, including
modules, and the constructors introduced by a sum are available only after
their definitions.

In a type definition the first local type of a given name hides an outer
one, even before the local definition. Use `nonrec` to see just the preceding
items and outer names. A nonrec definition cannot take part in a cycle.

```
type T = Int in
module M = {
  type A = T;
  type nonrec B = T;
  let x : T = 1;
  type T = Bool
} in
((true : M.A), (M.x : M.B))
```

The re-export `type T = T` takes the preceding T automatically.
So does `type T(a, b) = T(a, b)` with the same parameters in the same order.
Without a preceding definition that T is unbound. This also applies to
a single `type … in` binding. Other definitions such as `type T = [T]`
are still recursive. The word `nonrec` is reserved in type patterns. It
can still name a value, module or field.

## Signatures

The items of a signature are `let x : typ`, `type T = typ` and
`module M : signature`. Items follow the same scope rules as in modules. A
member without a type has type `?`. A signature declares a name once. Values and
modules share their names, and types have names of their own.

A module that is checked against a signature has the members that the signature
declares:

- Each value has the declared type, and each type member the declared definition.
  An error in a member is shown at its definition. The type of a member that
  differs is unknown to the members after it, so none is marked for the same error.
- A missing member is an error at the module.
- A hole that could still be a member, `?` or `let ? = 1`, stands in for the
  missing ones, so they are not reported.

A type such as `proof_of x end` can only be used where the value `x` is in scope.
For example, in `let x = true in { type T = proof_of x end }` the module's type
would still mention `x` after the `let` ends. Hazel marks the `let`. The same
rule applies to a value bound inside the module or its signature.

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

An annotation makes a module of its own, as does a signature around the binding that
declares it, and so does what computes one: a call, an `if`, a `case`, an element of
a list.

## Running

A module runs item by item and stays a module: `{ let x = 1 + 1 }` becomes
`{ let x = 2 }`. Its type items stay with it. A cast to a signature keeps the
members the signature declares, each cast to its declared type. A cast makes a
value forget nothing it knows of its types: `type T = Int` at `type T = ?` stays
`Int`, and a cast to `type T = Bool` is stuck from then on.

`==` and `!=` compare the values of members by name. The modules must have the
same type members with consistent definitions. If `?` hid a missing member or
a conflicting definition, the comparison waits. A function in a value member
makes comparison an error. A type declaration alone can mention a function.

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

A hole can supply a missing type member. If the signature gives only part of
its definition, a cast that asks for more has to wait. For example, in
`let m : { type T = ?; let x : Int } = { ?; let x = 1 } in m.x` the answer
is 1. Replacing `m.x` with `((m : ?) : { type T = Int; let x : Int }).x` waits
because the missing definition could be `type T = Bool`.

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

- **Implicit recursion for modules.** Only functions recur automatically, so
  use an explicit `fix (m : S) -> ...` for a recursive module or
  `fix (a : A, b : B) -> (..., ...)` for a pair that call each other.
- **Hidden types.** `type T;` in a signature is an item that is not finished: `T` is
  unknown, not hidden.
- `open` and `include` (issues #2260, #2261).

## For developers

Two rules hold across the code:

- **A closed signature records references to siblings by address**
  (`Grammar.member_ref`), including references to later types. Copying, comparing
  and substituting into a signature avoid capturing names. It is `Open` as written and
  `Closed` once read; `ClosedSig.t` is abstract, and everything that needs a member's
  type goes through `Typ.sig_members` or `Typ.resolved_items`. An open signature there
  raises `Sig.OpenSignature`: it is a bug where the type was read, not a user's error.
- **A label is not a binder.** Substitution may rename what an item binds, and the
  member keeps its label (`ModRenamed` in `Grammar.re`).

In a module, a missing operator binds more tightly than a semicolon
(`mod_gap` in `Skel`). `MakeTerm.module_body` groups adjacent operands of the
definition's sort back into its body. In `{ let x = 1 2; let y = 3 }` the gap
belongs to the definition of `x`. In a signature a gap has the precedence of
a semicolon (`mod_seq`). If the next operand starts a definition that
would need an `in`, `CanonicalCompletion.module_items` first reads its opener
as a module item. This keeps both definitions in `{ let x = 10 let y = 3 }`.

`TypeItems` determines which type a name refers to. `TypeDecl.resolve_items_in`
reads the definitions in dependency order. `Components.visit` finds the strongly
connected components and `Typ.tie` builds one shared recursive tuple for each
mutually recursive component. Plain aliases and self recursion use the ordinary
type declaration rules.

Start with `Sig.re` for the members of a signature. `TypeDecl.close` reads a written
one, and `Typ.path_sig` follows a path. The checker's cases are `Module`, `ModuleExp`
and `Dot` in `Statics.re`, with `ModuleHelpers.re` for a module against a signature. A
module runs in the `Module` case of `Transition.re`, and is cast by `seal` in
`Ascriptions.re`; which modules go through `?` is decided in `StaticsBase.at_unknown`.
What a type is called where it is shown is `Naming.called_here`. Which module a
variable is a second name for is noted by `ModuleNames.note` (`Ctx.var_entry`'s
`stands_for`), and `Typ.canonical_path` reads a path through it.
