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
let m : { type T; let x : T }         = { type T = Int; let x = 1 }
```

Signature items are `let name : Type` (value member), `type T = Type`
(manifest type member), `type T` or `type T(a)` (hidden type member) and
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

A module analyzed against a signature must define the members the signature
declares: each value member must have the declared type (with the signature's
own type members substituted) at its last definition — one a later item
shadows is only synthesized — and each type member must be defined as the
declared type, or, where the signature hides it, be a type with as many
parameters. A member's type error is reported on its definition; missing
members (`ModuleMissingMembers`) are reported on the module; a differing type
member is reported on its definition type (`ModuleTypeMemberMismatch`). When
one of the items is a hole (a hole item, or a binder with a hole where a member
could be bound) it may still become the missing members, so they are assumed
rather than reported and the module has the signature's type.

A signature written for a module **seals** it: `module A : S = e`,
`let a : S = e` and `(e : S)` leave out the members of `e` that `S` does not
have, and hide the types `S` hides. So does the signature expected of a module
written out (`f({ let x = 1; let y = 2 })`). There is no subtyping: everywhere
else two signatures have the same members, so a variable whose module has one
more than a function's parameter needs an annotation, `f((m : S))`.

### Hidden types

```
module A : { type T; let start : T; let read : T -> Int } =
  { type T = Int; let start = 0; let read(n) = n } in
A.read(A.start)       -- 0
A.start + 1           -- error: A.T is not Int
```

`type T` without a definition hides the type: outside the module it is `A.T`,
which equals only itself and is consistent with `?`. The path names the type,
so what has no path has none:

- Another name for the module gives the same type: after `module B = A`,
  `B.T` is `A.T` (see Statics). `module B : S = A` hides it anew.
- The hidden type of a module without a name is unknown: `f(A).start : ?`.
- A hidden type goes out of scope with the last name of its module. If only
  members of another module still name it, it becomes a type of the first of
  them.

The definition is shown nowhere outside the module. Where the path can be read
the type shows by it, and else by a name for the hidden type: `A~077.T`
below another `A`, `T` in a result. Values show as they are:
`A.start` is `0`.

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
a signature with a type member `T`. Nested paths follow value
members (`M.P` is a module-typed member of `M`). A type alias whose
definition is a signature also supports `S.T`, unless `S` hides `T`: `S` names
no module, so `S.T` is an error (`TypAbstractMemberOfSignature`). `P.x` on a labeled tuple
*type* alias still projects the label's type.

## Not Yet Supported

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
dynamics-only `ModVal(name, exp)` — an evaluated binding — and
`ModRenamed(labels, pat, exp)` — a `let` item with renamed binders.

**Signature items** (`sig_term`): `SigLet(pat)` (the pattern carries the
optional `: Type`), `SigType(tpat, typ)`, `SigTypeAbstract(tpat)`, `SigModule(mpat)` (the module name
pattern carries the optional `: Signature`), holes.

**Expression level**: `Module(list(mod_t))`, `ModuleExp(mpat, exp, exp)`.
**Type level**: `Sig(signature)`, `ProdProjection(typ, typ)` (`M.T`), where
`signature` is `Open(list(sig_t))` or `Closed(ClosedSig.t(sig_t))`.

### Signature types

`Typ.Sig` is a first-class type, in one of two readings. `Sig.re` exposes a
member view (`Sig.members`: `Val(x, τ)` / `TypeManifest(T, τ)` /
`TypeAbstract(T, parameters)`), skipping
holes and malformed items.

- **Open** is a signature as written. Its items scope sequentially: a later
  item may mention an earlier type member by name, or root a path at an
  earlier module member (`module P : S; let x : P.T`). The parser and
  `MakeTerm` produce only open signatures.
- **Closed** is the reading statics works with. Each item's type is written
  in terms of the context outside the signature, except that it refers to
  another member by where it is, a `TypeMember` leaf (`Grammar.member_ref`):
  how many signatures out the member's signature is, 0 for the item's own,
  and the path to the member in it (`T`, or `I.T` through a sub-module: what is
  projected from a type `S` is a projection from the leaf of `S`). A
  leaf is not a variable: no `Var` in a closed signature means a sibling, so
  no substitution can capture one. `Typ.sig_members` reads the members
  independently, each leaf replaced by its member's definition, or, with
  `~self`, by the path to the member from the module `self` names. The order
  of the items says nothing: each is found by its name, so two modules can
  each refer to a type of the other.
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
user error. Structural walks (`free_vars`, `count_unknowns`, `subst`,
`normalize`, closing) leave a leaf alone.
`Sig.items` gives the items in either reading, for syntactic walks:
printing, id collection, counting.

- `Typ.meet` on two signatures requires the same value-member names and the
  same type-member names (order-insensitive) and meets members pairwise. A
  signature is inconsistent with every other type constructor, including
  `Prod`. Before any member is compared, the hidden types of the two are
  paired by name, also those of sub-modules, and each pair is one new abstract
  type in both: never `?`, so that a member's type in terms of one is no other
  type. Where a type has several names (`type U = T`), any of them can be the one
  that hides it. A hidden type and a defined one do not meet.
- A path to a hidden type (`Typ.hidden_path`) is a head normal form: a
  `ProdProjection` that nothing reduces, in the canonical form of its module's
  path, equal only to itself. One with parameters is a type function, and so is
  one type with `abs a -> A.T(a)` (`Typ.written_as_function`). Reading a
  signature's members without a path (`Typ.sig_members` without `~self`) reads
  a hidden one as `?`.
- `Typ.coerce(~from, to_)` is what sealing does to a type. The types `to_`
  hides are first defined as the module defines them (`filled`); the module
  must then have the members of that, compared as anywhere else. A recursive
  type within is only compared.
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
  A name from outside that a member has too stays in the type, and is shown
  as what it stands for (`Naming.called_here`): beside `type T = Bool`,
  `{ let x : T; type T = Int }` shows as `{ let x : Bool; type T = Int }`.
  Printed where no context is at hand, a type variable from outside is renamed,
  never the member (`Typ.written_apart_by`).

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
  keeps its own, so the module-level meet reports it. So does one whose
  expected type mentions a type that the body defines only after it
  (`ModuleHelpers.checked_on_item`), which was not checked. The exported
  signature is closed (`ModuleHelpers.exported_type`): a type or module of the
  body that is a member is referred to by where it is, and one a later item
  shadows is spelled out.
- A `type T = ...` item whose definition is inconsistent with the signature's
  is marked on the definition (`Mark.ModuleTypeMemberMismatch`). This uses
  `Typ.is_consistent`, as ordinary type checking does, including alias
  expansion, binder renaming, recursive unfolding and holes. A hole does not
  excuse an inconsistent part elsewhere in the definition. The type is unknown
  to the members after it, so none is marked for the same difference.
- `ModuleHelpers.missing_items` produces `Mark.ModuleMissingMembers` on the
  module node. A hole in a binding position of the module stands in for the
  members it lacks.
- Within the body, a type the signature hides is the one the body defines
  (`Typ.sig_in_body`), and unknown before it does.
- A bare expression item shares its ids with its expression (`Mod.of_exp`,
  from both parsers): the expression's info is the item's, and its parent is
  the module.

Whether an expression is sealed by its expected type is `StaticsBase.fit`,
which `uexp_to_info_map` passes from an annotation through parentheses, the
parts of a tuple, the results of blocks and the branches of an `if` or a `case`
to where the module is, and not into arguments, functions or lists. `add` seals
there (`Typ.coerce`): the node's type is the signature, and its elaboration is
cast to it (`StaticsBase.coerced`). An item of a module written out that has no
annotation of its own only loses members (`Narrow`): what the signature around
it hides is hidden outside, and is known to the items after it.

Another name for a module is the same module. A binding notes on the context
entry of each variable it binds which module, by its path, the variable stands
for (`Ctx.var_entry`'s `stands_for`, set by `ModuleNames.note`): `A` after
`module B = A` or `let b = A`, `P.Inner` after `module I = P.Inner`, also in
parentheses, at the end of a block and in the parts of a tuple, whether a
`let` or the pattern of a `case` takes them apart. An annotation makes a module of its own, and so does what computes one: a call, an `if`, a
`case`, an element of a list. The first name bound to a module that has gone
out of scope (`let (b, c) = (module A = e in (A, A))`) is a module of its own,
and the others stand for it. `Typ.canonical_path` brings a path through any of
the names to the one path of the module. A module item bound to such a name is
exported with the other's hidden types by their paths (`module Inner = A` has
`type T = A.T`, `Typ.name_hidden`), and so is a module with a name checked
against a signature that says `type T = A.T`.

`ModuleExp(mpat, def, body)` is checked as `Let(pat, def, body)` and
elaborates to that `Let`. Where a value binder's scope ends (a `let` body, a
function's domain and codomain, a `case` arm), `Typ.leave_scope` reads a
type path rooted at a module it binds as what the path denotes in the scope, so a
path never outlives its root: `module M = { type T = Int } in let y : M.T =
1 in y` has type `Int`. A hidden type whose module goes becomes `type T` of the
first module left in the type that has it, by whose path the others are
written, or `?`. So the type of `fun (m : S, y : m.T) -> ...` has `?` for `y`, as
that of `fun (m : S) -> fun (y : m.T) -> ...` has. `Typ.meet` reduces a path on one side when the other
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
expression item is discarded once evaluated, and a `module` item is
elaborated to a `let` item before it reaches dynamics. A `type` item stays,
inert, with its definition closed at elaboration. A module whose items are
all `ModVal` or `type` items is a value. An item's label and the name it binds are
two things: where a value put into later items mentions a variable written as
an item's name, the item becomes `ModRenamed`, which binds a new name and keeps
the member's label. No program has such an item, so it is shown with the
label for a name, and the variable from outside bound to another around the
module, `let y' = y in { let y = e; … }` (`ModuleForms`, which also shows a
module bound by an elaborated `let` as `module A = e in …`).

`Dot` on a module value returns the named binding. Ascribing a module value
to a signature (`Ascriptions.re`) seals it: the signature's type members
come first, then the module's other type items a hole item in the signature
lets it keep, then the signature's value members in signature order, each cast
to its declared type, then, when a hole item could declare them,
the module's other value members as they are. A type item sealing drops, one
a later item of its name shadows or one the signature doesn't let it keep,
is replaced by its definition in the items after it, so the sealed module
mentions no type it doesn't bind. A module still evaluating leaves the
ascription stuck, and of two ascriptions the inner is done first.

A hidden type is unknown at run time: elaboration writes it as `?`
(`Typ.erase_hidden`), and `type T` as `type T = ?`. So a value of the wrong
type, which can only come from one of unknown type, is not caught at `A.T`. It
is caught by the module: where a signature hides types, the module is cast
twice, to the signature with the module's own definitions, then to the hiding
one. The first cast checks what `A.next` is given and gives, the second hides
it. The definitions in the first are marked (`Typ.mark_hidden`), and what
evaluation makes of them stays so (`Typ.as_hidden_as`): `true : A.T` that fails
in a module where `T` is `Float` shows as `true : T`, and a part of a type like
`(Int, Float)`, which has no name, as `?`. So do the types that a function of the
module was written with (`Typ.hide_name`). A function that is cast is of the type
it is cast to from there on, and a cast that says nothing new is dropped.
A member whose declared type has a `?` keeps that type beside its value
(`ModVal(x, v : ty)`), so that a sealed module, printed and checked again,
shows no more than it did. `ModVal` items compare equal to the literal binding they
display as (`Equality.re`): `let x = v`, or `module X = v` for a capitalized
name.
Two module values compare under `==` and `!=` member by name
(`Mod.paired_bindings`, in `DHExp.ty_comparable` and `DHExp.poly_equal`).

### Sort Fallback Patterns, Forms and Decorations

Mod→Exp and Sig→Typ fallbacks in remolding (`Segment.re`) and insertion (`Insert.re`), the semicolon special
case, the heterogeneous prefix forms (`mk_pre_c'` in `Form.re`), sort-specific
grout precedence (`Skel.re`), module semicolon decoration (`Arms.re`), and the
Menhir parser's `ModuleExp`/`ModItemModule` structure with `Conversion.re`'s
`mpat_of_pat`/`pat_of_mpat`.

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
| `src/language/term/Typ.re`              | `resolved_items`, `to_member_refs`, Sig meet and normalization, `path_sig`, `leave_scope`, `hidden_path`, `coerce`, `erase_hidden`, `fun_in` |
| `src/language/statics/TypeDecl.re`      | `resolve` a type declaration, `close`, `sig_item_scopes`, `read`   |
| `src/language/statics/Ctx.re`           | `newest_var_or_ctr`, `newest_tvar_or_var`: the newest binding of a capitalized name, and of a path root |
| `src/language/statics/ModuleHelpers.re` | Signature expectations per binder (`expected_pat_type`), `exported_type`, `sealed`, missing members |
| `src/language/statics/ModuleNames.re`   | Which module a name stands for                                     |
| `src/language/statics/Statics.re`       | Module/ModuleExp cases, `Dot` on signatures, `M.T` in types        |
| `src/language/statics/Mark.re`          | `ModuleMissingMembers`, `ModuleTypeMemberMismatch`, `ModuleMemberNotFound`, `ModuleMemberIsType`, `ModuleTypeMemberNotFound`, `TypWantModule`, `TypFreePathRoot`, `TypAbstractMemberOfSignature`, `CompareFun`, `SigDuplicateMember`, `SigLetNotAName` |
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
| `hazel-programs/docs/reference/module-signatures.hz` | The Module Signatures slide (signatures, signature errors) |
| `hazel-programs/docs/reference/module-sealing.hz` | The Sealing and Hidden Types slide |
| `src/web/app/explainthis/data/Sig*.re`, `Mod*.re`, `DotTyp.re`, `DotExp.re`, `LabelTerm.re` | Explain-this content: items, paths, member access and member labels |
