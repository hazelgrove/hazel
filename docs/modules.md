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

A type member may take parameters, `type Box(a) = (a, a)`: the member is the
type function, used as `M.Box(Int)` outside the module
(`docs/parameterized-types.md`).

### Signatures

```
let m : { let x : Int; let y : Bool } = { let x = 1; let y = true }
let m : { type T = Int; let x : T }   = { type T = Int; let x = 1 }
type MSig = { let x : Int }
let m : MSig = { let x = 1 }
```

Signature items are `let name : Type` (value member), `type T = Type`
(manifest type member) and `module Name : Signature` (sub-module member,
which may be capitalized). Items scope sequentially: `let x : T` may mention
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

A module analyzed against a signature must define the members the signature
declares, and may have others only in the two cases below. Each value member
must have the declared type (with the signature's own type members substituted)
at its last definition — one a later item shadows is only synthesized — and each
type member must be defined as the declared type. A member's type error is reported on its
definition; missing members (`ModuleMissingMembers`) are reported on the
module; a differing type member is reported on its definition type
(`ModuleTypeMemberMismatch`). When one of the items is a hole (a hole item,
or a binder with a hole where a member could be bound) it may still become the
missing members, so they are assumed rather than reported and the module has
the signature's type.

### Members a signature does not list

A module may have more members than its signature lists in two cases, and the
others are then left out, values and types alike:

1. **A module that is written out**, `{ let h = 1; let x = h }`, wherever it is
   checked against a signature: at a binding, as an argument, in a list, in a
   branch, as a function's result. Nothing else can use the others.
2. **Any module at which the signature is written**: `(m : S)`, `let a : S = m`,
   `module M : S = m`, and the last two as items. This is an explicit coercion.
   Signatures inside S do the same for the modules inside `m`.

```
let a : { let x : Int } = { let h = 1; let x = h } in a.x           -- 1
let a : { let x : Int } = { let h = 1; let x = h } in a.h           -- error: no member h
let f = fun (m : { let x : Int }) -> m.x in f({ let h = 1; let x = h })   -- 1
let m = { let h = 1; let x = 2 } in (m : { let x : Int }).x         -- 2
let m = { let h = 1; let x = 2 } in
let f = fun (m : { let x : Int }) -> m.x in f(m)                    -- error at m
```

Everywhere else the members must be exactly the signature's. There is no
subtyping and no coercion that is not written, so no member is dropped unseen: a
variable, a call or a path with more members is an error as an argument, in a
list, in a branch and as a function's result, and the error says to write the
signature at the module. Points to know:

- A member that is left out can be used in the module's own body, and errors in it
  still show. The type of a member that is kept may mention a type that is left
  out: `{ type T = Int; let x : T = 1 }` fits `{ let x : Int }`.
- A module inside one that is checked against a signature has the members of its
  own signature there already, for the items after it too: in
  `module M : { module N : { let x : Int } } = { module N = { let h = 1; let x = 2 }; … }`
  the rest of the body has no `N.h`. An annotation, `module N : { let h : Int; let x : Int } = …`,
  keeps `h` in the body when the signature of `M` is written at it.
- The signature is written at the expression itself, through parentheses only. In
  `let a : S = if c then m else n` the modules `m` and `n` are in branches, and in
  `let a : S = (let k = 1 in m)` the module `m` is the body of another `let`: write
  `(m : S)` there. So it is in `let (a : S, b) = (m, 1)` and
  `let p : (S, Int) = (m, 1)`, where it is written at a part of a tuple.
- The modules inside `m` are reached through signatures, not through a tuple, a list
  or a recursive type in one.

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

Values and types have names of their own, so a module and a type of one name do
not hide each other. A path starts at the later of the two that has members; in a
signature, a reference to a member says which it is (`Grammar.member_root`).
After its first name a path takes the module of that name, and the type if there
is none.

## Not Yet Supported

- **Abstract type members.** Signatures cannot yet declare `type T` without a
  definition, so there is no sealing of representations. `type T;` is read as an
  item that is not finished: `T` is unknown, not hidden.
- **Second names.** `module N = M` gives `N` the signature of `M`. That `N.T` and
  `M.T` are one type is known because both definitions are visible, not from the
  names; hidden types will need it.
- `open` / `include` (issues #2260, #2261).

## Architecture

### Sorts

Three sorts implement the surface syntax:

- **Mod** (`Sort.Mod`): module items — `let x = 1`, `type T = Int`, bare
  expressions
- **Sig** (`Sort.Sig`): signature items — `let x : Int`, `type T = Int`
- **MPat** (`Sort.MPat`): module name patterns — `M`, `M : { let x : Int }`

### Terms

**Module items** (`mod_term` in `Grammar.re`): `ModLet(pat, exp)`,
`ModType(tpat, typ)`, `ModuleMod(mpat, exp)`, `ModExp(exp)`, holes, and the
dynamics-only `ModVal(name, exp)` — an evaluated binding — and
`ModRenamed(labels, pat, exp)` — a `let` item with renamed binders.

**Signature items** (`sig_term`): `SigLet(pat)` (the pattern carries the
optional `: Type`), `SigType(tpat, typ)`, `SigModule(mpat)` (the module name
pattern carries the optional `: Signature`), holes.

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
  in terms of the context outside the signature, except that it refers to an
  earlier member by where it is, a `TypeMember` leaf (`Grammar.member_ref`):
  how many signatures out the member's signature is, 0 for the item's own,
  and the path to the member in it (`T`, or `I.T` through a sub-module). A
  leaf is not a variable: no `Var` in a closed signature means a sibling, so
  no substitution can capture one. `Typ.sig_members` reads the members
  independently, each leaf replaced by its member's definition, or, with
  `~self`, by the path to the member from the module `self` names.
  `ClosedSig.t` is abstract: building one asserts that of its items.

`TypeDecl.close` closes a type where statics reads it from the syntax (an
annotation's `Info.typ.ty`, alias definitions, type arguments, module
ascriptions). The context a later item is read in binds each earlier member
as a declaration of the program is bound, by its site, and closing replaces
those names by leaves, so no context entry holds a leaf. A type member's
definition is read by `TypeDecl.resolve`, as a `type` alias's and a module's
`type` item's are: with its own name and its parameters abstract, then made
recursive if it mentions itself. `TypeDecl.sig_item_scopes` gives each
written item the context it is read in, so closing and the cursor
inspector's walk over the written items agree. Closing a closed signature
closes each member alone, never re-reading it as mentioning a sibling.
`utyp_to_info_map` builds each node's closed type from its children's, so a
type is closed once, where it is read.

`Sig.closed` gives the items of a closed signature and raises
`Sig.OpenSignature` on an open one. Every operation that reads a member's
type (`meet`, `equal_up_to_aliases`, `fun_in`, `as_sig`,
`path_sig`, path normalization and runtime sealing) reads it through
`Typ.sig_members` or `Typ.resolved_items`, which go through `Sig.closed`, so
an open signature reaching one is a bug in where the type was read, not a
user error. Structural walks (`free_vars`, `has_unknown`, `subst`,
`normalize`, closing) leave a leaf alone.
`Sig.items` gives the items in either reading, for syntactic walks:
printing, id collection, counting.

- `Typ.meet` on two signatures requires the same value-member names and the
  same type-member names (order-insensitive) and meets members pairwise. A
  signature is inconsistent with every other type constructor, including
  `Prod`.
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
its members are read on their own, and `ModuleHelpers.expected_pat_type` assembles from them the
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
  signature is closed (`ModuleHelpers.exported_type`): a type or module of the
  body that is a member is referred to by where it is, and one a later item
  shadows is spelled out.
- A `type T = ...` item whose definition is inconsistent with the signature's
  is marked on the definition (`Mark.ModuleTypeMemberMismatch`). This uses
  `Typ.is_consistent`, as ordinary type checking does, including alias
  expansion, binder renaming, recursive unfolding and holes. A hole does not
  excuse an inconsistent part elsewhere in the definition.
- `ModuleHelpers.missing_items` gives the module `Mark.ModuleMissingMembers`.
  A hole in a binding position of the module stands in for the members it
  lacks, and they are not reported.
- `ModuleHelpers.without_extra_members` leaves out the members the signature does
  not declare, and the elaborated module is cast to the signature of the others.
  A hole item in the signature could declare any, so with one all are kept.
- For any other expression, `add` in `uexp_to_info_map`, where every expression's type
  meets the expected one, asks `ModuleHelpers.at_written_signature` for the type
  without the members left out, if the two do not meet and the expected type is
  written at the expression (`~ana_written`). An ascription and an annotated binding
  say so of what they hold, parentheses and projectors pass it on, and so does a
  module that is written out, to the definitions of its items.
- A bare expression item shares its ids with its expression (`Mod.of_exp`,
  from both parsers): the expression's info is the item's, and its parent is
  the module.

`ModuleExp(mpat, def, body)` is checked as `Let(pat, def, body)` and
elaborates to that `Let`. Where a value binder's scope ends (a `let` body, a
function's domain and codomain, a `case` arm), `Typ.leave_scope` reads a
type path rooted at a module it binds as what the path denotes in the scope, so a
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
type reports on `Fake` (`ModuleTypeMemberNotFound`). A hole item in the
signature could declare
the member, so under one the projection is unknown and nothing is
reported, in both positions. A value used as the root of a type path gets
`TypWantModule`, and a root nothing binds `TypFreePathRoot`. In type position, `utyp_to_info_map` threads a context
through signature items and resolves `M.T` through `Typ.path_sig`. In both
positions the member's label is an `InfoLabel`, whose `dot_labels` are the
members there are: what TyDi suggests and the inspector lists.
`==` on a module whose members include a function is `Mark.CompareFun`,
which names the member (`Typ.fun_in`).

### Dynamics

`Transition.re` evaluates `Module(items)` item by item: the first pending
item's definition is evaluated (evaluation contexts `EvalCtx.ModuleItem` and
`EvalCtx.ModuleVal`), its pattern is matched, the bindings extend the
environment for the remaining items, and each bound name becomes a
`ModVal(x, v)` item (replacing an earlier binding of the same name). The
evaluator runs the items after it on their own, and puts the finished ones in
front of what they became (`Transition.ModuleStep`), so that no step goes through
the finished ones again; the stepper shows the whole module at each step. A bare
expression item is discarded once evaluated, and a `module` item is
elaborated to a `let` item before it reaches dynamics. A `type` item stays,
inert, with its definition closed at elaboration, and so does a hole item, which
may be a member still to be written. A module whose items are all `ModVal` or
`type` items is a value; with a hole item it is finished, but no value. The
later items have an evaluated member's value already, so its name binds nothing
over them but the start of a type's path (`TyVar.PathRoot`). An item's label and the name it binds are
two things: where a value put into later items mentions a variable written as
an item's name, the item becomes `ModRenamed`, which binds a new name and keeps
the member's label, and shows as `let (y=y') = e`.

`Dot` on a module value returns the named binding. Ascribing a module value
to a signature (`Ascriptions.re`) seals it: the signature's type members
come first, then the module's other type items a hole item in the signature
lets it keep, then the signature's value members in signature order, each
ascribed to its declared type, then, when a hole item could declare them,
the module's other value members as they are. If the sealed module keeps hole
items, its items stay in the module's order. A cast says less about a value and
makes it forget nothing: a type member is what the module's definition and the
signature's say together, so `type T = Int` at `type T = ?` stays, and a cast to
`type T = Bool` is stuck from then on. A type item sealing drops, one
a later item of its name shadows or one the signature doesn't let it keep,
is replaced by its definition in the items after it, so the sealed module
mentions no type it doesn't bind. A module still evaluating leaves the
ascription stuck, and so does one, cast through `?`, that lacks a member of the
signature or has another type for a type member, as a labeled tuple without the
labels does.

A hole item can be an item of any name and type. As with label holes, a cast or a
selection waits as long as an item in the hole's place would give another result:
`(({ let x = 1; ? } : ?) : { let x : Int })` waits, as an `x` after this one would be
the member, and with `{ ?; let x = 1 }` it goes through. So it is where a module
goes through `?`: statics casts one of a known type to `{ ? }` where `?` is expected
(`StaticsBase.at_unknown`), a module in another first, and that cast stays with a
module that has a hole item (`Ascriptions.through_unknown`). Where nothing goes
through `?`, statics has said what the members are: `let m : { let x : Int } = { let
x = 1; ? } in m.x` is 1, and a member that the module lacks is `?` at its type. A
member that a hole signature does not declare is as one that went through `?`.
A module without a hole item never waits, and neither does one that goes where the
type has no `?`, whatever else in it is `?`.
A module that is a constructor's argument does the same: the sum types only have to
agree but for signatures with a hole item (`Ascriptions.meet_with_payload`), and the
argument's own cast decides.

Statics sees this from the types, so there is a limit: some modules with a hole item
go through `?` and do not wait. These are one that a type variable stands for
(`(typfun a -> fun (x : a) -> (x : ?))@<M>(m)`), one deeper in a recursive type than
its definition shows, and one in a type whose entries are not lined up yet, for a
label that is a hole. Filling the hole can change the result there. A hole in a
signature that a sum type names, too, is not waited for by a value that does not
use it: with `type S = + A({ let x : Int; ? }) + B`, `B` goes through at any sum
that has a `B` and an `A` of a module with an `x`.

`ModVal` items compare equal to the literal binding they
display as (`Equality.re`): `let x = v`, or `module X = v` for a capitalized
name.
Two module values compare under `==` and `!=` member by name
(`Mod.paired_bindings`, in `DHExp.ty_comparable` and `DHExp.poly_equal`).

### Sort Fallback Patterns, Forms and Decorations

Mod→Exp and Sig→Typ fallbacks in remolding (`Segment.re`) and insertion (`Insert.re`), the semicolon special
case, the heterogeneous prefix forms (`mk_pre_c'` in `Form.re`), sort-specific
grout precedence (`Skel.re`), module semicolon decoration (`Arms.re`), and the
Menhir parser's `ModuleExp`/`ModItemModule`, whose names are the `mpat` rule.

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
| `src/language/term/Typ.re`              | `resolved_items`, `to_member_refs`, Sig meet and normalization, `path_sig`, `leave_scope`, `fun_in` |
| `src/language/statics/TypeDecl.re`      | `resolve` a type declaration, `close`, `sig_item_scopes`, `read`   |
| `src/language/statics/Ctx.re`           | `newest_var_or_ctr`, `newest_tvar_or_var`: the newest binding of a capitalized name, and of a path root |
| `src/language/statics/ModuleHelpers.re` | Signature expectations per binder (`expected_pat_type`), `exported_type`, `sealed`, missing members, and those a signature leaves out |
| `src/language/statics/Statics.re`       | Module/ModuleExp cases, `Dot` on signatures, `M.T` in types        |
| `src/language/statics/Mark.re`          | `ModuleMissingMembers`, `ModuleTypeMemberMismatch`, `ModuleMemberNotFound`, `ModuleMemberIsType`, `ModuleTypeMemberNotFound`, `TypWantModule`, `TypFreePathRoot`, `CompareFun`, `SigDuplicateMember`, `SigLetNotAName` |
| `src/language/dynamics/transition/Transition.re` | Module evaluation, `Dot` on module values                 |
| `src/language/dynamics/transition/Ascriptions.re` | Sealing a module value to a signature                    |
| `src/language/dynamics/stepper/EvalCtx.re` | `ModuleItem`, `ModuleVal` evaluation contexts                   |
| `src/language/grammar/FormId.re`          | Module/Sig families + labels                                       |
| `src/haz3lcore/lang/Form.re`            | Module/Sig forms, `mk_pre_c'` helper                               |
| `src/haz3lcore/lang/MakeTerm.re`        | Module/Sig parsing with flattening                                 |
| `src/haz3lcore/pretty/ExpToSegment.re`  | Module, Sig and `ModVal` printing                                  |
| `src/menhirParser/Parser.mly`, `Conversion.re` | Text parser for module forms                                |

### In-Editor Documentation

| File                                         | What                                          |
| -------------------------------------------- | --------------------------------------------- |
| `hazel-programs/docs/reference/modules.hz`   | The Modules doc slide (construction, type access) |
| `hazel-programs/docs/reference/module-signatures.hz` | The Module Signatures slide (signatures, signature errors, members left out) |
| `src/web/app/explainthis/data/Sig*.re`, `Mod*.re`, `DotTyp.re`, `DotExp.re`, `LabelTerm.re` | Explain-this content: items, paths, member access and member labels |
