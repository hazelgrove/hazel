# Hazel Module System

## Overview

Hazel modules are first-class values whose types are **signatures**. A module
is written with curly braces containing semicolon-separated `let` and `type`
items; a signature is written with the same braces in type position and lists
value members (`let x : Int`) and type members (`type T = Int`). Signature
types are distinct from labeled tuple types: `{ let x : Int }` and `(x=Int)`
are inconsistent with each other.

At runtime a module evaluates item by item to a **module value**, a module
whose items are its exported bindings with their values (`{ let x = 1; let y
= 2 }`). Member access `m.x` reads the binding by name.

## Syntax

### Module Expressions

```
{ let x = 1; let y = true }           -- basic module
{ type T = Int; let x : T = 5 }       -- with type member
{ let a = 1; test a == 1 end }        -- with bare expression (side effect)
{ let m = { let x = 1 }; let y = m.x } -- nested modules
{}                                      -- empty module
```

Each item is one of:

- **`let` binding**: `let pat = exp` — binds a value (any pattern; each bound
  variable becomes a member)
- **`type` member**: `type T = typ` — introduces a type member, in scope for
  the items that follow and exported in the module's signature
- **`module` binding**: `module M = exp` — binds a module under a name that
  may be capitalized
- **Bare expression**: Any expression, useful for `test` assertions and side
  effects

Later items can reference earlier ones. When several items bind the same
name, the last binding is exported (`{ let x = 1; let x = 2 }.x` is `2`); a
type member declared twice is exported once, and members defined between the
two declarations see the earlier definition inlined.

### Signatures

```
let m : { let x : Int; let y : Bool } = { let x = 1; let y = true }
let m : { type T = Int; let x : T }   = { type T = Int; let x = 1 }
type MSig = { let x : Int }
let m : MSig = { let x = 1 }
```

Signature items are `let name : Type` (value member), `type T = Type`
(manifest type member), `type T` (abstract type member) and
`module Name : Signature` (sub-module member, which may be capitalized). Items scope sequentially: `let x : T` may mention
a `type T` declared earlier in the same signature. A member written `let x`
or `module M` without a type has type `?`. A signature declares each member
once: a later declaration of a name is an error (`SigDuplicateMember`) and
the first is the member; value and module members share a namespace, type
members have their own. A `let` item declares a member by name, so one whose
pattern is not a name, `let (a, b) : (Int, Int)`, is an error
(`SigLetNotAName`) and declares nothing.

```
module Outer : { module Inner : { let x : Int }; let y : Int } =
  { module Inner = { let x = 1 }; let y = 2 }
let outer : { let inner : { let x : Int } } = { let inner = { let x = 1 } }
```

A module synthesizes `module Inner : { … }` for a `module Inner = …` item and
`let inner : { … }` for a `let inner = { … }` item.

A module analyzed against a signature must define every member the signature
declares, each value member must have the declared type (with the signature's
own type members substituted) at its last definition — one a later item
shadows is only synthesized — and each type member must be defined as the
declared type. A member's type error is reported on its definition; missing
members (`ModuleMissingMembers`) are reported on the module; a differing type
member is reported on its definition type (`ModuleTypeMemberMismatch`).
Members the signature does not declare are sealed away at a coercion site and
a mismatch elsewhere (see Sealing below). When one of the items is a hole (a hole item,
or a binder with a hole where a member could be bound) it may still become the
missing members, so they are assumed rather than reported and the module has
the signature's type.

### Sealing

At a coercion site the module may export more members than the signature
declares. The sites are an ascription `(e : S)`, an annotated binder
(`let m : S = e`, `module M : S = e`, a module item under a signature) and an
application argument whose parameter type is a signature. The extra members
are sealed away: the binder has exactly the signature's type, `m.y` on a member
the signature omits is an error, and at runtime the module value keeps only
the signature's members. Sub-module members may themselves be wider than
declared, and the coercion is structural through tuples (`f(m, x)` is an
application with two arguments). The site's operand is found through
parentheses, the components of a tuple literal, and a function literal's
body, which is sealed to the expected codomain the way a functor body is to
its result signature; the parameter is matched exactly.

```
let m : { let x : Int } = { let x = 1; let y = 2 } in m.x    -- 1; m.y is an error
let f = fun (m : { let x : Int }) -> m.x in f({ let x = 1; let y = 2 })
```

Everywhere else signatures match exactly, as in OCaml: a wider module as a
list element, in an `if` branch, under a pattern annotation, or reached
through a variable of list or function type is a mismatch, and the message
says an ascription seals it. Function types are not contravariant; eta-expand
instead.

### Abstract type members and sealing

```
module Counter : { type T; let zero : T; let incr : T -> T; let get : T -> Int } =
  { type T = Int; let zero = 0; let incr = fun c -> c + 1; let get = fun c -> c }
in Counter.get(Counter.incr(Counter.zero))       -- 1
Counter.zero + 1                                  -- error: Counter.T is not Int
let c : Counter.T = Counter.incr(Counter.zero)    -- the path type names the abstract type
module C2 = Counter in (Counter.zero : C2.T)      -- an alias shares the abstract type
```

A signature item `type T` with no definition declares an abstract type
member. A module analyzed against the signature must define `T` (a missing
definition is a `ModuleMissingMembers` error, and a value member of the same
name does not count), and its value members are checked against the module's
own definition of `T`. Outside the module, `T` is known only as the path
`Counter.T`: a stuck type that is consistent with itself and with `?` and
nothing else. Two modules sealed by the same signature have distinct abstract
types. A module bound to another (`module C2 = Counter`, `let c = Counter`)
shares them, because a module variable's type exposes its own abstract members
as paths (`{ type T = Counter.T; ... }`). Only a path (a module variable, or a
member reached through one) can name an abstract type; projecting a member of
abstract type out of any other expression gives `?`. A signature alias names
no module, so it cannot name an abstract member: `S.T` with `type S = { type
T }` is an error (`TypAbstractMemberOfSignature`, on `T`); write `M.T` for a
module `M : S`. Manifest members are named through an alias as before.

In the editor, typing `type` inside a signature produces the bare `type T`
form; typing `=` after its type pattern upgrades it to `type T = …`. In a
module body `type` still produces `type T = …`.

### Module-typed functions

```
fun (m : { type T; let x : T; let f : T -> Int }) -> m.f(m.x)   -- : S -> Int
fun (m : { type T; let x : T }) -> m                            -- : S -> S
fun (m : { type T; let x : T }) -> m.x                          -- : S -> m.T~a1b
let get = fun (m : { type T; let x : T }) -> m.x in get(M) + 1  -- error: m.T escaped
let make = fun () -> ({ type U = Int; let y = 1 } : { type U; let y : U })
in let a = make() in let b = make() in (b.y : a.U)              -- error: distinct types
```

Functions take and return modules like any other value, with width
subtyping and sealing applied to arguments and results. Inside a body, a
parameter's abstract types are the paths `m.T`. A path cannot leave the
scope of its root: when a function body, a `let` body or a `case` arm is
typed (`Typ.avoid`), a path rooted at the binder is first reduced (a
manifest member is simply expanded), and one that is still abstract escapes,
except that a signature member defined as that path becomes abstract and
later members refer to it by name. So a function returning its module
parameter has type `S -> S`, and each call of a function returning a module
with abstract members yields a fresh abstract type (generativity).

An escaped abstract type (`Typ.Escaped`) is still abstract: consistent with
`?` and with itself, inconsistent with everything else, and closed, since it
names no binder. It prints as the path it came from plus a short tag of its
identity, because two escapes of one path are different types. So an escaped
value may be bound, passed to an unannotated function or given to a hole, and
using it where a concrete type is required is an error (`Mark.EscapedType`,
which says which side escaped). The same rule makes `module M : { type T; ...
} = ... in M.x` escape as a whole, while `M.x : M.T` inside the `in`.

Escaping is generative per application: `Typ.freshen_escaped` gives each call
its own identity, so `if b then get(m) else get(m)` is an error, two calls in
a tuple are not, and a value bound once and used twice is not. Identities are
derived from the application's id rather than generated, so re-checking an
elaboration yields the same type.

A parameter component annotated with an earlier component's member, `fun (m :
SHOW, x : m.T)`, is closed the same way, so the caller's argument is checked
against an escaped type and the call is an error naming it. What the caller
knows, that `m` is a particular module, cannot be written in an ordinary
arrow type; an implicit binder can hold it, and an ML sharing constraint for
ordinary module parameters is the missing feature.

Avoidance is lossy where the equation could be kept. A parameter component
annotated with an earlier component's member is erased along with the
result, so nothing is checked at the call:

```
let dup = fun (m : SHOW, x : m.T) -> (x, x) in
let out : (String, String) = dup(ShowInt, 3) in out   -- no error, runs to (3:String, 3:String)
```

An ordinary arrow has nowhere to bind `m`, so `?` is the sound reading. An
implicit binder does have that binder, and marking the parameter `implicit`
keeps the equation and reports the annotation (see "Implicit modules"). Only
the spelling for an ordinary module parameter, an ML sharing constraint, is
missing.

### Implicit modules

```
type SHOW = { type T; let show : T -> String } in
let implicit ShowInt = { type T = Int; let show = string_of_int } in
let implicit ShowBool = { type T = Bool; let show = fun b -> ... } in
let show = fun (implicit S : SHOW, x : S.T) -> S.show(x) in
   -- show : (implicit S : SHOW, S.T) -> String
show(3) ++ show(true)          -- "3true": S resolved to ShowInt, then ShowBool
show(ShowBool, true)           -- passed explicitly: the arity includes S
let count = fun (implicit S : SHOW, n : Int) -> n in count(3)   -- error: ambiguous
show("s")                      -- error: no instance fits
```

A parameter component `implicit S : SIG` (`Pat.Implicit`) binds a module of
signature `SIG` that callers may leave out, and it makes `S` an implicit
instance inside the body. `let implicit M = ...` (in an expression or as a
module item) declares `M` an instance for the rest of its scope
(`Ctx.ImplicitEntry`); only such bindings take part in resolution. The
function's type is an ordinary arrow whose domain carries the binder as a
component, `(implicit S : SHOW, S.T) -> String` (`Typ.Implicit`): the
binder scopes over the later components and the codomain, so type-level
operations thread it (`Typ.implicit_binders`, `subst_path_root`,
`meet_dom`).

At a call `f(args)` with `p` domain components, `k` of them implicit and
`n = p - k` explicit, the argument decides how the implicit ones are
supplied (`Implicits.re`). A literal tuple's items are the components:
walking the domain left to right, an implicit component takes the current
item when items beyond the `n` explicit ones remain and that item is a
module fitting the component's signature; otherwise it is resolved. If items
are left over and there is one explicit component, the whole tuple is that
component's argument (so `g((true, 1))` fits `(implicit S : SHOW, (S.T,
Int))`). A non-literal argument counts as one component when `n = 1` and as
its product type's arity otherwise. A resolved component
searches the instances in scope for those whose type fits its signature; if
several fit, the explicit arguments' types and then the expected type narrow
them. One left is the instance; none is `ImplicitNotFound`, several is
`ImplicitAmbiguous`, both on the application, and a hole is passed in the
instance's place so evaluation proceeds around the error. A failure names
the signature and the type members the call requires of the instance, `no
implicit instance of SHOW with T = String`: matching each component that
mentions the binder against the type supplied there, and the codomain
against the expected type, reads those members off (`Implicits.member_eqs`).
An unannotated binder has no signature to name, so the message leaves it
out rather than printing an unknown type. The application
also carries the "S is ShowInt" message when instances were resolved. Binders are
instantiated left to right in the later components and the codomain: a
resolved or passed binder by its instance's path, an unresolved one by
avoidance (`Typ.avoid`). The instances are spliced into the elaborated
argument (with ids derived from the application's), so the runtime sees an
ordinary application and incremental evaluation re-keys on the elaboration.

Instances should not seal their type members: `let implicit M : SHOW = ...`
makes `M.T` abstract, so no argument type can select `M`. Declare instances
unannotated or with a manifest signature, and annotate their function
members: an unannotated `fun b -> ...` types as `? -> String`, which fits
every `{ let show : X -> String }`. When one binder's signature depends on
another's, prefer a manifest type member, `implicit S : { type T = E.T; let
show : T -> String }`, which the type member of an instance decides. An instance must be a module
(`ImplicitBinderNotModule`), and an implicit binder type belongs only in an
arrow domain (`ImplicitBinderPosition`). Tuples are compared componentwise
at analysis positions (`Typ.ana_meet`), so a module passed for an implicit
parameter may be wider than its signature.

### Member Access and `module`

```
let m = { let x = 1; let y = 2 } in m.x            -- 1
module M = { let x = 1; let y = 2 } in M.x + M.y   -- 3
module M : { let x : Int } = { let x = 42 } in M.x -- 42
```

The `module` keyword binds a module under a lowercase or capitalized name and
accepts an optional signature annotation. Capitalized names are otherwise
parsed as constructors, so `let M = ...` does not bind a module. Inside a
module body, `module Inner = { ... }` is an item.

TyDi (type-directed completion) suggests value member names after `m.` in
expression position and type member names after `M.` in type position.

### Qualified Type Access (`M.T`)

Type members are accessed in type position with dot notation:

```
module M = { type T = Int } in let x : M.T = 6 in x
module M = { type A = Int -> Bool; type B = A } in let f : M.B = fun x -> x > 0 in f
module M = { module P = { type S = Int } } in let x : M.P.S = 5 in x
let m = { type T = Int } in let y : m.T = 6 in y
module M = { type T = Int } in module N = M in let x : N.T = 5 in x
type S = { type T = Int } in let x : S.T = 1 in x
```

`M.T` resolves through the type of the variable `M`: a variable whose type is
a signature with a manifest type member `T`. Nested paths follow value
members (`M.P` is a module-typed member of `M`). A type alias whose
definition is a signature also supports `S.T`. `P.x` on a labeled tuple
*type* alias still projects the label's type.

## The standard library as modules

```
List.map([1, 2, 3], fun x -> x * 2)     -- [2, 4, 6]
String.of_int(42) ++ String.uppercase("ok")
Float.sqrt(9.0) >. Float.pi
Option.map((Some(2), fun x -> x + 1))
```

Every builtin keeps its flat name, so `String.length` and `string_length`
are the same function and no existing program changes meaning. The modules
are built in `BuiltinsModules.re` from the same builtin records the flat
names come from: the signature's member types and the module's member values
are both derived, so a member cannot drift from the function it names, and
the member IS the implementation rather than a copy of it. A module builtin
is an ordinary constant whose type is a signature and whose value is a
module whose items are already evaluated, which is what the environment
requires of anything it hands to a program.

`SHOW` and `ORD` are shipped as signature types, with an instance per base
type: `ShowInt`, `ShowFloat`, `ShowBool`, `ShowString`, `OrdInt`,
`OrdFloat`, `OrdString`. Their type members are manifest, since resolution
selects an instance by that member. They are NOT ambient: a program marks
what it wants, which is one line per instance.

```
let implicit A = ShowInt in
let show = fun (implicit S : SHOW, x : S.T) -> S.show(x) in
show(3)
```

Making them ambient is a language decision rather than a library one, and it
needs a priority or coherence rule first: with none, a program that writes
its own instance for a base type under any other name makes every call
ambiguous against the shipped one.

## Not Yet Supported

- **Abstract type members.** Signatures cannot yet declare `type T` without a
  definition, so there is no sealing of representations and no path types.
- `open` / `include` (issues #2260, #2261).

## Architecture

### Sorts

Three sorts implement the surface syntax:

- **Mod** (`Sort.Mod`): module items — `let x = 1`, `type T = Int`, bare
  expressions
- **Sig** (`Sort.Sig`): signature items — `let x : Int`, `type T = Int`, `type T`
- **MPat** (`Sort.MPat`): module name patterns — `M`, `M : { let x : Int }`

### Terms

**Module items** (`mod_term` in `Grammar.re`): `ModLet(pat, exp)`,
`ModType(tpat, typ)`, `ModuleMod(mpat, exp)`, `ModExp(exp)`, holes, and the
dynamics-only `ModVal(name, exp)` — an evaluated binding.

**Signature items** (`sig_term`): `SigLet(pat)` (the pattern carries the
optional `: Type`), `SigType(tpat, typ)`, `SigTypeAbstract(tpat)`,
`SigModule(mpat)` (the module name pattern carries the optional
`: Signature`), holes.

**Expression level**: `Module(list(mod_t))`, `ModuleExp(mpat, exp, exp)`.
**Type level**: `Sig(signature)`, `ProdProjection(typ, typ)` (`M.T`), where
`signature` is `Open(list(sig_t))` or `Closed(ClosedSig.t(sig_t))`.

### Signature types

`Typ.Sig` is a first-class type, in one of two readings. `Sig.re` exposes a
member view (`Sig.members`: `Val(x, τ)` / `TypeManifest(T, τ)`), skipping
holes and malformed items.

- **Open** is a signature as written. Its items scope sequentially: a later
  item may mention an earlier type member by name, or root a path at an
  earlier module member (`module P : S; let x : P.T`). The parser and
  `MakeTerm` produce only open signatures.
- **Closed** is the reading statics works with. Each item's type is written
  in terms of the context outside the signature, except that it names an
  earlier type member by a `TypeMember` leaf, which is not a variable: no
  `Var` in a closed signature means a sibling, so no substitution can
  capture one. `Typ.sig_members` reads the members independently, each leaf
  replaced by its member's definition. `ClosedSig.t` is abstract: building
  one asserts that of its items.

`Typ.close` closes a type where statics reads it from the syntax (an
annotation's `Info.typ.ty`, alias definitions, type arguments, module
ascriptions). It turns a mention of an earlier type member into its leaf,
resolves paths rooted at earlier module members, and expands an outer alias
named like a later type member. The context a later item is read in binds
each earlier member independently, so no context entry holds a leaf. A type member's definition is read by
`Typ.alias_def`, as a `type` alias's and a module's `type` item's are:
closed with its own name abstract, then made recursive if it mentions
itself. `Typ.sig_item_scopes` gives each written item the context it is
read in, so closing and the cursor inspector's walk over the written items
agree. Closing a closed signature closes each member alone, never
re-reading it as mentioning a sibling. `utyp_to_info_map` builds each
node's closed type from its children's, so a type is closed once, where it
is read.

`Sig.closed` gives the items of a closed signature and raises
`Sig.OpenSignature` on an open one. Every operation that reads a member's
type (`has_fun`, `meet`, `equal_up_to_aliases`, `fun_in`, `as_sig`,
`path_sig`, path normalization and runtime sealing) reads it through
`Typ.sig_members` or `Typ.resolved_items`, which go through `Sig.closed`, so
an open signature reaching one is a bug in where the type was read, not a
user error. Structural walks (`free_vars`, `count_unknowns`, `subst`,
`normalize`, closing) leave a leaf alone.
`Sig.items` gives the items in either reading, for syntactic walks:
printing, id collection, counting.

- `Typ.meet` on two signatures requires the same value-member names and the
  same type-member names (order-insensitive) and meets members pairwise. A
  signature is inconsistent with every other type constructor, including
  `Prod`.
- `Typ.coercion(ctx, ~from, ~to_)` is coercive subtyping, checked only where
  the subsumption step runs with `~coercible` set: `Asc`, `Let` and `Ap` set
  it on their operand, and the transparent forms (parentheses, projectors,
  filters, closures) and tuple-literal components pass it on
  (`StaticsBase.subsume`, used by `fixed_typ`, `expectation_mismatch_mark`
  and `syn_ana_ok_common`). It tries `meet` first; failing that, structurally
  through tuple components, a signature fits a signature that declares a
  subset of its members (`Typ.sig_sub`, on the resolved members of both). It
  returns the signature as written, which is what seals the binder's type.
- `Typ.path_sig` resolves a module path (`Var(M)`, `M.P`) to its closed
  signature. A root is whichever of a type alias and a value variable of
  that name was bound later; a value counts only if its type is a
  signature. `weak_head_normalize` uses it for `ProdProjection`, falling
  back to the labeled-tuple projection.
- A closed signature prints its members as they are, a leaf as its name: a
  written `{ type T = Int; let x : T }` displays as written, and so does a
  module's synthesized signature, `{ type T = Int; let x = 1 : T }` having
  type `{ type T = Int; let x : T }`. A member before the body's last
  declaration of a type name has that name expanded, since the signature's
  member is the later declaration.

### Statics

The `Module(items)` case in `Statics.re` checks the body item by item. A
`let` or `module` item is bound by the `Let` arm's `let_binding` and
`let_finish`, so recursion detection, pattern checking and exhaustiveness
are the `let`'s; its marks (an inexhaustive pattern) land on the item.
When the module is analyzed against a signature,
`ModuleHelpers.expected_members` reads the signature's members in the
body's context (an outer alias named like a type the body declares is
expanded), and `ModuleHelpers.expected_pat_type` assembles from them the
expectation on each binder pattern with the names it holds to it: a
component the signature says nothing about is left to synthesis, and where
two expectations on one component cannot be met together the later names
are left unconstrained, so the module as a whole reports the disagreement.
The definition is analyzed against the pattern's own type with the
expectation filling what the pattern leaves open, so a user annotation is
checked against the signature on the annotation and the definition against
the annotation. Only names no later item rebinds are expected anything of.
After checking:

- The module's type is `ModuleHelpers.sealed`: a member checked against
  the signature on its item takes the signature's type where the two
  disagree (the disagreement having been reported there); any other member
  keeps its own, so the module-level meet reports it. The exported
  signature is closed: the body's own type names are expanded in it.
- A `type T = ...` item whose definition is inconsistent with the signature's
  is marked on the definition (`Mark.ModuleTypeMemberMismatch`). This uses
  `Typ.is_consistent`, as ordinary type checking does, including alias
  expansion, binder renaming, recursive unfolding and holes. A hole does not
  excuse an inconsistent part elsewhere in the definition.
- `ModuleHelpers.missing_items` produces `Mark.ModuleMissingMembers` on the
  module node (an abstract type member the module does not define counts
  as missing); members the signature does not declare are sealed away by
  `Typ.coercion` at a coercion site and are a mismatch elsewhere. Any other
  expression of signature type analyzed against a signature that declares
  members it lacks gets the same mark instead of a generic mismatch
  (`StaticsBase.expectation_mismatch_mark`), so a module variable or a
  function argument names its missing members too.
  A hole in a binding position of the module stands in for the members it
  lacks, and a hole item in the signature for the members it does not
  declare; neither is reported.
- A bare expression item shares its ids with its expression (`Mod.of_exp`,
  from both parsers): the expression's info is the item's, and its parent is
  the module.

`ModuleExp(mpat, def, body)` is checked as `Let(pat, def, body)` and
elaborates to that `Let`. Where a value binder's scope ends (a `let` body, a
function's domain and codomain, a `case` arm), `Typ.avoid` reads a type path
rooted at a module it binds as what the path denotes in the scope, so a
path never outlives its root: `module M = { type T = Int } in let y : M.T =
1 in y` has type `Int`. `Typ.meet` reduces a path on one side when the other
is an abstract type variable, so `m.T` with `type T = a` meets `a`. `Dot(e, x)` on a signature-typed `e` is module
member access, decided once from `e`'s type and sharing nothing with tuple
projection after that: the label `x` is the member, at the member's type.
When `e` is a module path (a module variable, the newest binding of its
name, or a member of one, `M.P`), the members are read through it, so a
member declared with a type member's name is typed by the path:
`module M = { type T = Bool; let x : T = true } in M.x` has type `M.T`,
which means `Bool`. Any other `e` has its members spelled out. A member
the signature lacks is reported on the label
(`ModuleMemberNotFound`, or `ModuleMemberIsType` when `x` names a type
member) while the dot carries the same as a message, the way `M.Fake` in a
type reports on `Fake` (`ModuleTypeMemberNotFound`); labeled tuples follow
the same design (`LabelNotFound` on the label, `Message.TupleLabelNotFound`
on the dot). A hole item in the
signature could declare
the member, so under one the projection is unknown and nothing is
reported, in both positions. A value used as the root of a type path gets
`TypWantModule`, and a root nothing binds `TypFreePathRoot`. In type position, `utyp_to_info_map` threads a context
through signature items and resolves `M.T` through `Typ.path_sig`; TyDi
receives the member names via `ModuleMemberExpected`.
`==` on a module whose members include a function is `Mark.CompareFun`,
which names the member (`Typ.fun_in`).

### Dynamics

`Transition.re` evaluates `Module(items)` item by item: the first pending
item's definition is evaluated (evaluation contexts `EvalCtx.ModuleItem` and
`EvalCtx.ModuleVal`), its pattern is matched, the bindings extend the
environment for the remaining items, and each bound name becomes a
`ModVal(x, v)` item (replacing an earlier binding of the same name). A bare
expression item is discarded once evaluated; a `type` item is dropped, and a
`module` item elaborated to a `let` item, before either reaches dynamics. A
module whose items are all `ModVal` is a value.

`Dot` on a module value returns the named binding. Ascribing a module value
to a signature (`Ascriptions.re`) keeps the signature's value members in
signature order, ascribes each to its declared type, and drops the rest,
unless a hole item in the signature could declare them, when they stay as
they are;
type members have no runtime content. A cast to an abstract path type
(`M.T`) is likewise a no-op: elaboration normalizes manifest paths away, so a
path reaching the runtime is abstract. `ModVal` items compare equal to the
literal binding `let x = v` (`Equality.re`), and display as `let x = v`.
Two module values compare under `==` and `!=` member by name
(`Mod.paired_bindings`, in `DHExp.ty_comparable` and `DHExp.poly_equal`).

### Sort Fallback Patterns, Forms and Decorations

Mod→Exp and Sig→Typ fallbacks in remolding (`Segment.re`) and insertion (`Insert.re`), the semicolon special
case, the heterogeneous prefix forms (`mk_pre_c'` in `Form.re`), sort-specific
grout precedence (`Skel.re`), module semicolon decoration (`Arms.re`), and the
Menhir parser's `ModuleExp`/`ModItemModule` structure with `Conversion.re`'s
`mpat_of_pat`/`pat_of_mpat`.

The bare `type T` signature form is `Form.SigTypeAbstract`, listed before
`SigType` so that `type` typed in a signature expands to it (expansion takes
the first matching form). `Insert.upgrade_bare_sig_type` runs when `=` is
inserted: if the pieces to the left of the caret are a bare `type` tile in
the Sig sort followed by at most one type-pattern token (and whitespace), the
tile is relabeled to the manifest form with its `=` missing, so the ordinary
backpack put-down completes `type T = ¦`. Deleting that `=` runs the inverse,
`Insert.downgrade_bare_sig_type` (from `Destruct`): the tile becomes the bare
form again and the old definition is left dangling as a stray type, to be
removed or reattached by retyping `=`. A module-body `type T = _` has no bare
form and stays an incomplete tile waiting for `=`. In the text parser the
bare form is
`SigItemTypeAbstract` (`Parser.mly`: `TYP tpat` inside a signature).

### Cursor Inspector and Statics Info

Module items are `InfoMod`, carrying the member the item declares (the
bound pattern's type for `let`/`module` items, the declared type for `type`
items), the item's marks and co-contexts. Items are ancestors of their
patterns and definitions. `Mod.pat` and `Mod.def` give an item's written
parts for code that walks them (composition, probe targets). Sig items are
`InfoSig`, carrying the member the item declares, closed; the inspector shows
either sort of item as its member, `x : Int` or `T = Int`.

Statics classes the parts of a path by what they name, not by their
syntax: a root that names no type (`M` in `M.T`, also an unbound name or a
value of unknown type) is `Typ.ModuleRef`, a projection out of a module
`Typ.ModuleProjection`, and the label naming the member `Typ.ModuleMember`
(`Exp.ModuleMember` for `x` in `m.x`). The root's message is
`Message.ModulePath`, the path and the module's signature (unknown for a
value of unknown type), or `TypeAlias` when the root is a signature or
tuple alias. A projection out of something that is neither a module nor a
tuple says so (`ProdProjectionUnknownLeft`) without repeating the left's
error. Messages the inspector and `ErrorPrint` (the CLI) both show are built
once, as `ErrorPrint` parts, so their wording cannot drift.

---

## Key Files

| File                                    | Purpose                                                            |
| --------------------------------------- | ------------------------------------------------------------------ |
| `src/language/term/Sort.re`             | Sort enum with `Mod`, `Sig`, and `MPat`                            |
| `src/language/term/Grammar.re`          | `mod_term` (incl. `ModVal`), `sig_term`, `mpat_term`, `Module`/`ModuleExp`, `Sig` |
| `src/language/term/Sig.re`              | Sig term utilities, the member view, `closed` and `items`          |
| `src/language/term/ClosedSig.re`, `.rei` | Closed signature items, abstract                                  |
| `src/language/term/Mod.re`              | Mod term utilities and evaluated-binding helpers                   |
| `src/language/term/MPat.re`             | MPat term utilities                                                |
| `src/language/builtins/BuiltinsModules.re` | The standard library grouped into modules, and the shipped implicit instances |
| `src/language/term/Typ.re`              | `close`, `sig_item_scopes`, `alias_def`, `extend_ctx`, Sig meet and normalization, `path_sig`, `fun_in` |
| `src/language/statics/Ctx.re`           | `newest_var_or_ctr`, `newest_tvar_or_var`: the newest binding of a capitalized name, and of a path root |
| `src/language/statics/ModuleHelpers.re` | Signature expectations per binder (`expected_members`, `expected_pat_type`), `sealed`, missing and extra members, module references in written types |
| `src/language/statics/Statics.re`       | Module/ModuleExp cases, `Dot` on signatures, `M.T` in types, implicit binders in `Fun`/`Ap` and in types |
| `src/language/statics/Implicits.re`     | Resolution of implicit parameters at applications                  |
| `src/language/statics/Mark.re`          | `ModuleMissingMembers`, `ModuleTypeMemberMismatch`, `ModuleMemberNotFound`, `ModuleMemberIsType`, `ModuleTypeMemberNotFound`, `TypWantModule`, `TypFreePathRoot`, `CompareFun`, `SigDuplicateMember`, `SigLetNotAName`, `TypAbstractMemberOfSignature` |
| `src/language/statics/StaticsBase.re`   | `subsume` picks `Typ.coercion` or `Typ.meet` for the mismatch hooks |
| `src/language/dynamics/transition/Transition.re` | Module evaluation, `Dot` on module values                 |
| `src/language/dynamics/transition/Ascriptions.re` | Sealing a module value to a signature                    |
| `src/language/dynamics/stepper/EvalCtx.re` | `ModuleItem`, `ModuleVal` evaluation contexts                   |
| `src/language/grammar/FormId.re`          | Module/Sig families + labels                                       |
| `src/haz3lcore/lang/Form.re`            | Module/Sig forms, `mk_pre_c'` helper                               |
| `src/haz3lcore/zipper/action/Insert.re` | `=` upgrade of a bare `type T` signature item                      |
| `src/haz3lcore/lang/MakeTerm.re`        | Module/Sig parsing with flattening                                 |
| `src/haz3lcore/pretty/ExpToSegment.re`  | Module, Sig and `ModVal` printing                                  |
| `src/menhirParser/Parser.mly`, `Conversion.re` | Text parser for module forms                                |

### Tests

| File                                       | What                                                                      |
| ------------------------------------------ | ------------------------------------------------------------------------- |
| `test/statics/Test_Statics_Modules.re`     | Signature synthesis, annotations, Sig/Prod distinctness, `M.T`            |
| `test/statics/Test_Statics_Implicits.re`   | Resolution, explicit passing, ambiguity and not-found marks, binder marks |
| `test/Test_Typ.re`                         | `Typ.Sig`, `Typ.Coercion`, `Typ.SigPaths`, `Typ.Implicit`: meet, coercion, paths, strengthening |
| `test/evaluator/Test_Evaluator_Modules.re` | Module values, member access, sealing at runtime                          |
| `test/evaluator/Test_Evaluator_Implicits.re` | Resolved and explicitly passed instances at runtime                     |
| `test/Test_Elaboration.re`                 | Modules elaborate to modules                                              |
| `test/Test_TyDi.re`                        | Value/type member completion                                              |
| `test/Test_Menhir.re`, `Test_MakeTerm.re`, `Test_ExpToSegment.re` | Parsing and round-trips                            |
| `test/Test_Editing.re`                     | `Editing.SigAbstract`: bare `type T` and the `=` upgrade; `Editing.Implicit`: the `implicit` tiles |
| `test/statics/Test_Statics_Properties.re` | `Root type mentions no internal binder` (QCheck, signatures generated)     |

### In-Editor Documentation

| File                                         | What                                          |
| -------------------------------------------- | --------------------------------------------- |
| `hazel-programs/docs/reference/modules.hz`   | The Modules doc slide (construction, type access) |
| `hazel-programs/docs/reference/module-signatures.hz` | The Module Signatures slide (signatures and their errors) |
| `hazel-programs/docs/reference/module-sealing.hz` | The Module Sealing slide (width sealing) |
| `hazel-programs/docs/reference/module-abstract-types.hz` | The Module Abstract Types slide (abstract members, module-typed functions). The four slides were one until its `let` chain hit the evaluator stack limit in the Web Worker |
| `hazel-programs/docs/reference/module-implicits.hz` | The Module Implicits slide (instances, resolution, explicit passing, errors); a separate file for the same reason |
| `src/web/app/explainthis/data/Sig*.re`, `Mod*.re`, `DotTyp.re`, `DotExp.re`, `LabelTerm.re`, `Implicit*.re` | Explain-this content: items, paths, member access and member labels |
