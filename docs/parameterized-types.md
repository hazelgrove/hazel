# Parameterized Types

This document describes parameterized types and multi-binder polymorphism
in Hazel: the surface syntax, how the type-level and value-level forms
relate, and how statics, elaboration and evaluation implement them.

## Surface syntax

Hazel accepts declarations such as:

```hazel
type Option(a) =
  + None
  + Some(a)
in
let x : Option(Int) = Some(3) in
...
```

and multi-parameter declarations:

```hazel
type Either(a, b) =
  + A(a)
  + B(b)
in
let x : Either(Int, Bool) = A(3) in
...
```

Each parameter has kind `Type`. A declaration with `n` parameters introduces
a type constructor of *tuple-arrow* kind `(Type, ..., Type) -> Type`.
Applying that constructor to its `n` type arguments at once produces an
ordinary type. Tuple-arrow kinds are atomic: they admit neither implicit
partial application nor over-application of a multi-param constructor; a
partial application defers its missing arguments explicitly with `_` (see
*Deferred type arguments* below).

- `Either(Int, Bool)` — well-kinded, becomes a regular `Type`.
- `Either(Int)` — rejected as `expects 2 type arguments, got 1`.
- `List(Int, Bool)` (for a 1-parameter `List`) — rejected as
  `expects 1 type argument, got 2`.
- `Either((Int, Bool))` — extra parens make `(Int, Bool)` a single
  tuple-typed argument, so this is also a 1-of-2 arity error.
- `List((Int, Bool))` — a list of pairs (single-arg application whose
  argument is a `Prod`).

An annotation with a kind error is marked once, at the ill-kinded part;
that part then stands for `?`, so `let x : Either(Int) = A(3)` does not
also report a mismatch on `A(3)`. The `?` still has the constructors of the
type function written there: `let x : M.Res(Int) = Done(3)`, one argument
short, does not report `Done`, a constructor of module `M`'s type that only
the annotation can find, as an unknown name. A type hole applied to arguments,
`?(Int)`, is a hole, just as an applied expression hole `?(1)` is.

Recursive aliases remain implicit, matching existing Hazel type aliases:

```hazel
type List(a) =
  + Nil
  + Cons(a, List(a))
in
...
```

Recursion is fully supported, including non-uniform recursion such
as `type List(a) = + Nil + Cons(a, List((Int, a)))` (see *Higher-kinded
recursive types* below).

The prelude's `Option(a)` (`None`, `Some`) and `Either(a, b)` (`L`, `R`) are
parameterized this way.

## `typfun`, `poly`, `abs` and `type T(a) = …`

Four forms bind type variables. Two belong to values and two to types, and
it helps to keep them apart:

| Form | Level | What it is | Its type or kind |
|---|---|---|---|
| `typfun a -> e` | value | a *type abstraction*: a value that takes a type argument | a `poly` type |
| `poly a -> t` | type | the type of a `typfun` | kind `Type` |
| `abs a -> t` | type | a *type function*: maps types to types | kind `Type -> Type` |
| `type T(a) = t` | declaration | shorthand for `type T = abs a -> t` | `T` has kind `Type -> Type` |

### `typfun` and `poly`: polymorphic values

`typfun` is System F's big lambda (Λ). It makes a value that is
parameterized by a type, and `e@<T>` applies it to a type:

```hazel
let id : poly a -> a -> a =
  typfun a -> fun x : a -> x
in
id@<Int>(3)
```

You can put the same parameter groups on the name of a definition.

```hazel
let id@<a>(x : a) = x in id@<Int>(3)
```

The group `@<a>` binds `a` in every later parameter, the result
annotation and the body. Groups can alternate. For example,
`let first(x : Int)@<a>(y : a) : Int = x in first(3)@<Bool>(true)`
gives `3`. Each group stands for one `fun` or `typfun`.
The same shorthand works on [module definitions](modules.md#parameters-on-a-definition).

The type of a `typfun` is a `poly` type, with the same binders. Several
type variables can be bound at once, and one type application then
supplies all of them:

```hazel
let map : poly a, b -> (a -> b, [a]) -> [b] =
  typfun a, b -> fun (f, xs) ->
    case xs
    | [] => []
    | h :: t => f(h) :: map@<a, b>(f, t)
    end
in
map@<Int, String>(string_of_int, [1, 2, 3])
```

- The binder list may be parenthesized: `typfun (a, b) -> …`,
  `poly (a, b) -> …`.
- In a type application, commas separate arguments: `f@<Int, Bool>` is
  two arguments, while `f@<(Int, Bool)>` is one argument, a tuple type.
- `poly a, b -> t` and the curried `poly a -> poly b -> t` are different
  types, just as a function of a pair differs from a curried function.
  The curried one is the type of `typfun a -> typfun b -> …` and is
  applied one argument at a time, `f@<Int>@<Bool>`.
- Binder names do not matter: `typfun b, a -> …` checks against
  `poly a, b -> …` with `b` standing for the first type argument, and
  `poly a, b -> a -> b` is the same type as `poly x, y -> x -> y`.
- A name may be bound only once per binder list: `typfun a, a -> …` and
  `poly a, a -> …` mark both `a`s as duplicates. Nesting is fine:
  `poly a -> poly a -> a` shadows.

A `poly` type is an ordinary type (kind `Type`): values have it, and it can
appear anywhere a type can, as in the higher-rank argument of
`poly a, b -> (poly c -> c -> c, a, b) -> (a, b)`.

### `abs` and `type T(a) = …`: type functions

`abs` is the type-level counterpart of `fun`: `abs a -> t` is a function
from types to types. It is not the type of any value; it must be applied
before anything can have the resulting type. Its usual use is as the body
of a type alias, and the header form `type T(a) = t` is shorthand for it:

```hazel
type Option = abs a -> + None + Some(a) in   # same as type Option(a) = … #
type Either = abs a, b -> + L(a) + R(b) in   # same as type Either(a, b) = … #
let x : Option(Int) = Some(3) in
...
```

Both spellings give the alias the same kind and its constructors the same
polymorphic schemas. Only `abs` can write a *curried* type function, which
can be partially applied:

```hazel
type Result = abs err -> abs ok -> + Error(err) + Ok(ok) in
type StringResult = Result(String) in   # kind Type -> Type #
let r : StringResult(Int) = Ok(1) in
...
```

Higher-kinded type parameters (`type Functor(f : Type -> Type) = …`) are not
supported; the parameters of `abs` and of `type T(…)` have kind `Type`.

### Deferred type arguments

An uncurried type function is partially applied by writing `_` for the
arguments to supply later, just as `f(1, _)` partially applies a function:

```hazel
type Result(err, ok) = + Error(err) + Ok(ok) in
type StringResult = Result(String, _) in   # kind Type -> Type #
let r : StringResult(Int) = Ok(1) in
...
```

An application with `k` deferred slots is a type function of those slots,
taken in the order they are written: `Result(String, _)` has kind
`Type -> Type` and means `abs ok -> Result(String, ok)`, and
`Triple(_, Int, _)` has kind `(Type, Type) -> Type`. The deferred
application may be named by an alias, applied inline
(`Result(String, _)(Int)`), or deferred again
(`type Step1 = Triple(Int, _, _) in type Step2 = Step1(_, String) in
Step2(Bool)`). Constructors instantiate through it as through the full
application, so `Ok(1) : StringResult(Int)` is `Ok@<String, Int>(1)`, and
`case` exhaustiveness sees the same sum.

- Supplied and deferred slots together must match the callee's arity:
  `Result(_)` is `expects 2 type arguments, got 1`.
- Only a type function has slots to defer: `Int(_)` and
  `(poly a -> a)(_)` are marked as for any other argument. A hole callee
  stays gradual: `?(Int, _)` is a hole.
- Unapplied, a deferred application is a type function, so
  `let x : Result(String, _) = …` is a kind error (`Type -> Type` where
  `Type` is expected), marked once on the annotation.
- `_` defers only as a bare argument slot. Parenthesized (`T((_))`) or
  anywhere else (`[_]`, `(Int, _)`) it is still an error, and the
  explicitly unlabeled tuple item `(_ = Int, a = Bool)` is unchanged.

Statics keeps the application as written (`Info.typ.user_term`, printing,
the cursor inspector and ExplainThis show `Result(String, _)`; the `_`
has cls `Deferral` and kind `Type`). `TypDeferral.expand` turns it into its
type function, `abs d -> Result(String, d)`, binding fresh renamings that
neither the callee nor the supplied arguments mention, so the expansion
captures nothing: `abs a -> F(a, _)` applied to `Int` is
`abs d -> F(Int, d)`, which applied to `Bool` is `F(Int, Bool)`. `Typ.beta`,
`weak_head_normalize` and `normalize` step a deferred application to its
expansion (a type function is a weak head normal form), so `meet`,
constructor lookup and the recursive-family checks see through it, and
semantic equality (`Typ.fast_equal`) compares it as its expansion, so
`Result(String, _)` equals `abs ok -> Result(String, ok)`. A deferred
application is never a recursive family instance (`Typ.recursive_spine`).

### Telling them apart

`poly` and `abs` look alike but mean different things:

```hazel
type IdP = poly a -> a -> a in   # a type: the polymorphic identity's #
type IdA = abs a -> a -> a in    # a type function: IdA(Int) = Int -> Int #
let f : IdP = typfun a -> fun x -> x in
let g : IdA(Int) = fun x -> x + 1 in
(f@<Int>(1), g(1))
```

`f` is one polymorphic value, used at a type with `f@<Int>`. `g` is an
ordinary monomorphic function whose type is computed by applying `IdA` to
`Int`. Using a type function where a type is needed (`let y : IdA = …`) is a
kind error, and applying a `poly` type to arguments (`IdP(Int)`) is an
error: only type functions take type arguments.

Constructors of parameterized types bridge the two levels: `Some` has the
schema `poly a -> a -> Option(a)`. Hazel instantiates it from the expected
type (`let x : Option(Int) = Some(3)`), or at `?` when the expected type
says nothing, and it can also be instantiated explicitly: `Some@<Int>(3)`.
An unknown type says nothing, so `Some` is instantiated at `?` there and
takes no type argument afterwards: `let f : ? = Some in f@<Int>(3)` has no
error but gets stuck, while it runs with `f : poly a -> a -> Option(a)`, so a
less precise annotation can stop a working program.

### Implicit quantification

`typfun` and `poly` can usually be left out (#1270):

```hazel
let id : a -> a = fun x -> x in              # poly a -> a -> a #
let swap = fun (p : (a, b)) -> case p | (x, y) => (y, x) end in
let k : poly a -> a -> a = fun x -> x in     # typfun inserted #
(id@<Int>(1), swap@<Int, Bool>((1, true)), k@<String>("s"))
```

A lowercase type name that nothing in scope binds is quantified by the binding
whose annotation it is written in, and a term checked against a `poly` gets the
`typfun` it lacks. `ImplicitQuantification.rei` states the rules: which names,
where the `typfun` goes, and what is displayed (see also
`CodeViewable.view_typ`). What a written name means is as with Haskell's
scoped type variables:

> The type variables of an annotation, those of its outermost `poly` (written, or
> put in by the first rule), can be named in the whole definition that it
> annotates. What binds the name again further in hides it: a written `typfun` or
> `type`, or the outermost `poly` of an annotation, in the definition that one
> annotates.

So `poly a -> poly b -> …` names both, `let (f, g) : (poly a -> …, poly a -> …) =
(…, …)` names each `a` in its own entry, and a `poly` further inside, as in
`[poly a -> a -> a]`, names nothing: who needs its variable writes the `typfun`,
as the error says. Where the definition writes `typfun b` for `poly a`, the
variable is `b`, and `a` is an error that says so (`Ctx.Called`). After a `let a`
or `module a` in the definition, `a.t` is a type of that module, but `a` alone
still counts as a use of the variable. So `let f : a -> a = let n =
(module a = { type t = Int } in type u = a in 1) in same` marks a polymorphic
`same`, as the `typfun` goes around the whole definition.

A `typfun` that Hazel puts in for a `fun` checked against a `poly` does not bring
the name of the `poly` into scope, unless the `poly` is the annotation's
outermost. So renaming a variable in the type of `twice : (poly a -> a -> a) ->
(Int, Bool)` never changes the types or the result of a program elsewhere. (The
error for a name that is not bound may have another hint.)

What meets in several files:

- **Which binding quantifies.** A `let` does, and so does each `let` line of a
  signature, for itself: after
  `module M : { let id : a -> a } = { let id = fun x -> x }`, write
  `M.id@<Int>(1)`. A module function quantifies like a `let`, in order of
  first use in its parameters and result. For example,
  `module Table(K : Key(k), V : Sum(v)) = …` takes
  `Table@<String, Int>(Name, Price)` when neither name is already bound.
  In `let f : { let x : a } -> b -> a = …`, the result type makes `a`
  a parameter of `f`. Its first use is in the signature, so `f@<Int, Bool>`
  gives `Int` to `a` and `Bool` to `b`. If the result were `Int` instead,
  only the line `let x : a` would quantify `a`, and `f` would take just `b`.
  A `module` annotation on the name itself, a signature's `module` line and
  a `type` do not quantify. With `type Stack(a) = { let empty : [a] }`,
  `module M : Stack(a) = …` reports that `a` is not found. Inserting a type
  parameter here would turn `M` into a function and make `M.empty` invalid.
  Write `module M : poly a -> Stack(a) = …` to do that explicitly.
- **Tests in a definition.** A `typfun` that goes around a whole definition goes
  around its tests, too, and they run only where it is given a type: in
  `let f : a -> Int = (test (let _ : Option(a) = None in false) end; fun x -> 1)
  in 5` there is no test to run and no error, though without the `a` in it the
  test runs, and fails.
- **Items and lines.** `ModuleHelpers` gives an item its line as an annotation
  that is not written there, so the item cannot name the type variables of its
  line. An item that quantifies names of its own is matched with its line as a
  written `typfun` is: with the line `let k : a -> b -> a`, both
  `let k = fun x -> fun y -> x` and `let k(x : c)(y : d) = x` fit, and
  `let k(x : c) = fun y -> x`, which takes one type argument and not two, does
  not.
- **Type exports.** A module literal under an implicit `typfun` exports no
  type aliases, as under a written one, since they may mention its binders:
  after `module M : poly a -> { let x : [a] } = { type T = a; let x = [] }`,
  there is no `M.T`, nor `N.M.T` if `M` is in a module `N`.

### Keywords

`typfun` is a keyword everywhere. `poly`, `abs` and `rec` are keywords in
type positions. So that `abs` reads only as the type-function keyword, the
integer absolute-value builtin is called `abs_int` (next to `abs_float`). A
label with one of these names is printed in backticks.

## Naming

| Concept | AST | User-facing |
|---|---|---|
| Type-level: parameterized type applied to args — `Either(Int, Bool)` | `Typ.TypParamAp(typ_t, typ_t)` | "Type parameter application" |
| Multi-arg bundle inside a `TypParamAp` | `Typ.TypTuple(list(typ_t))` | "Type parameter argument tuple" |
| Deferred argument slot — `_` in `Result(String, _)` | `Typ.Deferral`, only a slot of a `TypParamAp` argument | "Deferred type argument" |
| Type-level type function — `abs a -> body` | `Typ.TypAbs(tpat_t, typ_t)` | "Type-level function" |
| Value-level type abstraction — `typfun a -> e` | `Exp.TypFun(tpat_t, exp_t, option(Var.t))` | "Type Function Literal" |
| Binder list — `a, b` in `poly a, b -> t` | `TPat.Tuple(list(tpat_t))` | "Type binder tuple" |
| Alias head — `T(a, b)` in `type T(a, b) = t` | `TPat.Param(tpat_t, list(tpat_t))` | "Parameterized type alias" |

`TypTuple` only ever appears as the second argument of a `TypParamAp`, or
as the type argument of a value-level `TypAp` (`e@<A, B>`). It has no kind
on its own; its elements must match the callee's tuple-arrow kind.

The tylr forms are `FormId.TypFun` (`typfun … ->`, sort `Exp`),
`FormId.TypAbs` (`abs … ->`, sort `Typ`) and `FormId.Poly` (`poly … ->`,
sort `Typ`). The Menhir tokens are `TYP_FUN` and `TYP_ABS`, and the Menhir
AST nodes are `TypFun(tpat, exp)` and `TypAbsType(tpat, typ)`.

Multi-binder forms take their binders all at once. `TPat.binders_of`
flattens a binder list, and `Typ.subst_many` substitutes for all of them
simultaneously (renaming apart first when an argument mentions a binder),
so permuted names never capture. `Typ.shared_binders` does the same when
two multi-binder `poly`s or `abs`es meet.

A hole alone, as in `poly ? -> …` or `typfun ? -> …`, is a binder list that is
not written yet (`TPat.binds_any_number`). It stands for any binders, one or
more, in statics as in a cast, and takes those of the other side. In
`poly ?, ? -> …` each hole stands for one.

## Parsing & disambiguation

Source-level `T(args)` is always a `Typ.TypParamAp(T, arg)` at the AST. The
disambiguation between "multi-arg" and "single-arg-tuple" is in the *shape*
of the argument:

- `T(a, b)` → `TypParamAp(T, TypTuple([a, b]))` — multi-argument application.
- `T((a, b))` → `TypParamAp(T, Prod([a, b]))` — single argument that is a
  tuple type. (Hazel's structured editor preserves the user's extra parens
  by producing a `Parens(Prod([…]))`-shaped tile that the term builder
  unwraps to `Prod`; the `TypTuple` form is *only* produced when the comma
  list sits directly under `T(...)` without extra wrapping.)
- `T(a)` → `TypParamAp(T, a)` — single argument, not in a `TypTuple`.
- `T(a=Int, b)` → `TypParamAp(T, TypTuple([Prod([a=Int]), b]))` — a labeled
  argument is a tuple of one label, as it is in `T(a=Int)`. So a label is
  never an argument by itself, and `T(a=Int, a=Bool)` repeats none. The
  same goes for `T(_ = Int, b)`, whose argument is the tuple `(_ = Int)`, and
  not `Int`.

`MakeTerm.typ_args` and the Menhir parser implement this lift;
the sum-variant extractor reverses it locally when a `Cons(a, b)` shape
sits in a sum-type position (so a constructor variant with a tuple payload
remains a `Prod`, not a `TypTuple`, and `Cons(a=Int, b=Bool)` has one payload
with two labels).

## Kinds

```ocaml
type TypKind.t =
  | Unknown
  | Type
  | Arrow(list(t), t);
```

`Arrow([k1, …, kN], r)` renders as `(k1, …, kN) -> r` (single-arg as
`k -> r`). `Unknown` renders as `?` and is the kind assigned to unbound
type variables and unknown types — it propagates consistently like
`Typ.Unknown`, so a free `L` in `Cons(a, L(a))` produces only one error
(the free-variable mark on `L`) instead of also erroring on the surrounding
application.

`TypKind.apply_slots` consumes an entire argument list at once against a
single `Arrow`, so a multi-binder `T : (k1, …, kN) -> R` is atomic. A
deferred slot (`None`) counts toward the arity, and the application then
has the arrow kind of its deferred slots, `Type -> R` for one and
`(Type, Type) -> R` for two. A
*curried* arrow `T : Type -> Type -> Type = Arrow([Type], Arrow([Type],
Type))` consumes one argument per `TypParamAp` node, with the partial
application's residual kind exposed to the next outer site. Both helpers
absorb `Unknown` callees: applying any args to `Unknown` yields `Unknown`.

Kind comparison uses `TypKind.consistent` (similar to `Typ.is_consistent`):
two kinds are consistent if `Unknown` could be refined to make them match.

The `Mark.TypParamApplyArityMismatch` is emitted by the `status_for_node`
helper of `Statics.utyp_to_info_map` when the argument count differs from
the kind's arity at a `TypParamAp` site. Its message reads:

```
The type function expects 2 type arguments, got 1
```

`Mark.TypParamApplyNonArrowKind` is emitted when the callee has kind `Type`
(not an arrow at all).

The `TypExpectation.AnyKindExpected` variant distinguishes alias-body
positions (where any kind is fine — the alias inherits the body's kind)
from value-annotation positions (where the kind must be `Type`).
`Statics.TyAlias` passes `AnyKindExpected` so curried alias bodies and
partial parameterized applications used as alias bodies don't get spurious
`expected Type, got Type -> Type` marks.

The rules for kinds are in one place, `Kinding.judge`. It gives a type's kind
and the type with its ill-kinded parts replaced (below), each when it is asked
for, so that asking for the kind alone looks no further than it has to. During
the main statics traversal (`Statics.resolved_utyp_to_info_map`) each written
type's kind is asked for once, after its children's, which are given to it as
recorded (`~known`, by `StaticsBase.Map.kind_of`), and is stored on
`Info.typ.typ_kind`. Per-node kind checks, inspector payloads (`Message.Kind` /
`Message.TypeFunction`), and `ExplainThis` read `typ_kind` there, and
`Kinding.erase_kind_errors` is given the recorded kinds of a type that has been
traversed. What has no info yet is judged with none given: a declaration
(`TypeDecl.resolve`, for `TyAlias` and a module's `type` items),
the body of a `rec`, whose kind its variable needs before the body is visited
(below), and types that are not written, such as the entries of a module's type.
`test/statics/Test_Statics_Kinds.re` checks the recorded kinds against those that
random types were made for. `TyAlias` threads the alias's kind through `Ctx` (so
downstream `Var(name)` references read it in O(1) via
`Ctx.lookup_tvar_typ_kind`) and `utpat_to_info_map`'s `~alias_kind` parameter
(so the cursor inspector at the alias's name shows the matching kind).

`rec R -> body` has the kind of its body, and so has `R`, as the name of a
declaration has the declaration's. `type T = rec R -> abs a -> + Leaf +
Branch(R(a))` is thus the same type function as `type T(a) = + Leaf +
Branch(T(a))`, and needs applying wherever a type is expected. No annotation
says so: `Kinding.judge` reads the kind off the body with `R` at the
unknown kind, which is enough as every parameter has kind `Type`. The body is
then checked with `R` at the kind found, so `R(a)` and a bare `R` in one body
are not both well kinded. Where the body's kind is that of `R` itself (`rec R
-> R`), or is not finite (`rec R -> abs a -> R`), what stays unknown is
consistent with any kind, and the type is an error (see *Contractive
definitions*).

`Kinding.erase_kind_errors` replaces the ill-kinded parts of a type with
`?`: an unapplied type function, or an application with the wrong number
or kinds of arguments, or whose callee is not a type function. Statics
analyzes annotations, type arguments and alias definitions against the
erased type, so each kind error is marked once, at its own site, instead
of cascading into a mismatch on the annotated term. Each such `?` holds the
type function it replaces, at unknown arguments (`Typ.ill_kinded`), and
`Typ.get_sum_constructors` looks for constructors there.

## Schemas of parameterized constructors

Sum constructors from parameterized declarations are registered with
polymorphic schemas. For `Either(a, b)`:

- `A` has schema `poly a, b -> a -> Either(a, b)`
- `B` has schema `poly a, b -> b -> Either(a, b)`

Multi-binder schemas use a single `Poly` whose binder is a
`TPat.Tuple([a, b, …])` — *not* a curried chain of single `Poly`s.
Substitution and equality treat the binder list element-wise via
`TPat.binders_of`, which returns `[tpat]` for a single binder and the
elements of a `Tuple`. The `TypParamAp` reduction zips a `TypTuple`
argument against the tuple binder element-wise in one substitution step.

When an expected type is available, such as `Either(Int, Bool)`,
constructor checking uses the instantiated sum so `A(3)` is checked against
`Int -> Either(Int, Bool)`.

A type definition brings constructors into scope when it leads to a sum
through names, projections, parentheses and `rec` only
(`TypeDecl.bind_constructors`): `type T = M.T` brings those of `M.T`, and
`type L = M.List` the polymorphic ones of the family. A type application on
the way stops it, wherever it is met, so that neither
`type IntOption = Option(Int)` nor an alias of `M.IntOption` hides the
polymorphic `Some`. For that, a module's type members keep their
applications unreduced.

Such a member, `(abs a -> + N + C(a))(Int)` once its family is spelled out, is
shown to the user applied, as `+ N + C(Int)`: every type that is displayed
first goes through `Typ.as_displayed`, which reduces the applications of a
written `abs`. Only then is an outermost implicit `poly` hidden or dimmed, and
each node given ids of its own. Applying needs no context and expands no name,
so `M.T` stays `M.T`, and a recursive family's application stays as it is.

When several sum types in scope declare a constructor of the same name,
`ConstructorStaticsHelpers.resolve` asks `MatchedTyp.constructor` for the
declaration in the expected sum. It uses the declaration id to choose the
entry, including for parameterized types. An anonymous sum can supply the
type directly. Without an expected sum, the innermost declaration wins.

## Elaboration of polymorphic constructors

When a polymorphic constructor appears in an analytic position — at any
nesting depth — elaboration makes the implicit type instantiation explicit
by wrapping the bare constructor in an internal `TypAp` node. For
`A(3) : Either(Int, Bool)`:

```text
Asc(Ap(TypAp(A, TypTuple([Int, Bool])), 3), Either(Int, Bool))
```

Single-argument cases (`Some(3) : Option(Int)`) keep a bare
`TypAp(Some, Int)` without a `TypTuple` wrapper.

Naming the family again leaves its arguments unchanged. After
`type B = Box`, a constructor expected at `Box(Int)`, `B(Int)` or a field
of that type takes `Int` in all three cases (`Typ.unfold_to_family`).

A constructor holds its argument as it is, and evaluation does not look at it.
So `C(e)` is elaborated with `e` cast to what `C` takes, and a constructor
that is not applied where it stands is elaborated under a cast to its own type,
`C : Int -> T` (`StaticsBase.ascribe_constructor`). Evaluation never drops that
cast: other casts go on top of it, and what is left where the constructor is
called casts the argument (`Ascriptions.cast_function`, `cast_constructor` for a
`poly`), as for a builtin. That is no step of the program, and this one cast is
not shown. (A partial application has a cast to its own type too, but only
where that type asks for labels, which the rest of the arguments then get from
it. That one is shown, as nothing else in the value says what it asks for.) At
runtime a constructor without an argument that is ascribed a more
precise type takes that type on: `None : Option(?)` at `Option(Int -> Int)`
holds functions from there on.

A variable in a pattern can be taken for more than is known of the value, by
what is written beside it: in `[0, x]` against a `[?]`, `x` is an `Int`. The
variable then casts the value. Nothing else in a pattern does.

The inner `Constructor` node keeps its *polymorphic schema* as its type
ascription, fully normalized so no alias names leak into the elab. For
`Cons` the annotation is the `poly`-quantified form of the result sum
(aliases like `List` expand to their underlying `Rec` body inside the
`Poly`). Re-statics on the elaborated term is well-typed because `TypAp`
expects a `Poly`-typed callee and the constructor carries exactly that. At
runtime, `TypAp(Constructor(c, Some(Some(Poly(_, body)))), tau)` specializes
the schema by substituting `tau` for the binder, stepping to
`Constructor(c, Some(Some(subst(tau, _, body))))`. For multi-arg
applications the runtime substitutes a `TypTuple`'s elements element-wise
against the `TPat.Tuple` binder in one step. The constructor stays a final
value, now carrying a monomorphic (and still normalized) ascription.

Monomorphic constructors (e.g. `B` in `type T2 = + A(Int -> Int) + B`) have
a ctx schema that is just their declaring alias `Var("T2")` — an opaque
name that would hide arrow types inside the sum from
`DHExp.ty_comparable`'s `Typ.has_fun` check. Their annotation uses the
site-normalized specialized type instead, which unfolds the alias to
`Sum[A(Int -> Int), B]` and lets dynamics reject equality comparisons on
values that might hide functions.

Constructors whose schema is not actually polymorphic (e.g. a bare tag from
`type x = + A`) are never wrapped.

## Higher-kinded recursive types

A parameterized recursive type like `type List(a) = + Nil + Cons(a, List(a))`
is the fixed point at kind `* → *` of the type-level function that takes `a`
and produces the sum body — i.e.

\[
  \mathit{List} \;=\; \mu X{:}* \to *.\; \lambda a.\; +\, \mathit{Nil}
  \;+\; \mathit{Cons}(a, X(a))
\]

Hazel stores this as `Rec(List, TypAbs(a, Sum[Nil, Cons(a,
TypParamAp(Var("List"), a))]))`: the `Rec` binder names the higher-kinded
fixed point and the inner `TypAbs` exposes the type-level abstraction over
`a`. Inside the body, `Var("List")` refers to the `Rec` binder and has kind
`* → *`, so `TypParamAp(Var("List"), arg)` is well-formed for any `arg`.

The application `TypParamAp(Var("List"), Int)` is the canonical normal form
for `List(Int)`. After alias resolution it becomes `TypParamAp(Rec(List,
TypAbs(a, …)), Int)`, and `weak_head_normalize` intentionally leaves it in
that shape — *it is the WHNF*. Eagerly β-reducing through the `TypAbs`
would expose the body's self-references to a binder that no longer wraps a
`TypAbs`, leaving them ill-formed.

To peer inside a higher-kinded recursive type (for constructor matching,
sum extraction, type meet across `Sum`/`Rec` shapes, etc.), use
`Typ.unfold_once`. It performs one step of the standard μ-unrolling rule:

\[
  \mu X{:}\kappa.\; F \;\equiv\; F[\mu X / X]
\]

For `TypParamAp(Rec(name, TypAbs(p, body)), arg)` it substitutes the whole
`Rec(name, …)` for `Var(name)` in `body`, then β-reduces with `arg`
(`Typ.beta`, which takes a `TypTuple` of matching arity in one step for a
multi-binder `TypAbs`). The resulting body has self-references of the shape
`TypParamAp(Rec(name, TypAbs(p, body)), <inner_arg>)` — each one is the
recursive family applied at the relevant inner argument, exactly the
canonical encoding for that specialization. For uniform recursion
`<inner_arg> = arg`; for non-uniform recursion `<inner_arg>` may be a
transformation of `arg`.

#### The name in an unfolding

Any type equal to \(\mu X.\,F\) may stand for \(X\) in its unfolding. Where a
type reaches its family by an alias, `Typ.unfold_once` puts the alias there:
`Tree(Int)` unfolds to `+ Leaf + Node(Tree(Int), Int, Tree(Int))`, so expected
types, messages and the cursor inspector show a payload as the user would
write it, and not as `(rec Tree -> (abs a -> …))(Int)`.

This is as sound as an alias in any written type. Statics names each binding
by the place that makes it (`TyVar.at`), so its name has one meaning wherever
it is in scope, and substitutes its definition in a type that leaves its
scope. A path unfolds to the `rec` form, which carries the path as its name:
`M.Tree(Int)` to `+ Leaf + Node((rec Tree -> …)(Int), …)`, shown as
`+ Leaf + Node(M.Tree(Int), …)`.

### How a type is shown

A type that statics writes out carries in its annotation the names it was
written by, with their arguments (`IdTagged.called`): normalizing `Tag(Int)`
gives its definition with that name on it. Substitution goes into the
arguments. Comparison and hashing do not see the names, so what is remembered
by hash gives back no names (`Typ.nameless`). What decides whether a result is
still fresh compares them too (`Equality.with_annotations`), as results show
them.

`Naming.called_here` answers what a type is called where a context is in scope,
and every place that shows a type goes through it. It shows, of these, the
first that can be read there and means the type: a name the type was written by,
its own name, another name of that name (`U` for `type U = T`, a module's
`M.T`). Else it writes the type out. So `Age` is not shown for `Size` where both
are `Int`, and a shadowed `T` is shown as what it stands for. Only a variable
that stands for no type, as `a` in `typfun a -> …`, is shown with a tag where
it is shadowed (`a~077`).

### Where this matters

- `get_sum_constructors` unfolds `TypParamAp(Rec, _)` (`unfold_recursive`,
  which repeats `unfold_once` until the head is not recursive) to extract the
  constructor map for a parameterized recursive type. `MatchedTyp.head` does
  the same for any other shape.
- `meet` compares two uses of one family by their arguments, and unfolds any
  other pair with a recursive type in it (see below).
- `normalize` treats `TypParamAp(Rec(_, TypAbs(_, _)), _)` as a normal form,
  so recursive types do not infinitely expand.
- Constructor elaboration carries the canonical
  `TypParamAp(Rec(_, TypAbs(_, _)), _)` form in
  `Constructor(_, Some(Some(_)))` annotations, so re-statics on evaluated
  results meets and unfolds them correctly even after the original
  `type List(a) = …` alias has been stripped from the elaboration.

### Labeled tuples

A type function that gives a labeled tuple is one at its arguments: with
`type Box(a) = (x = a)`, a lone `1` at `Box(Int)` is lifted into `(x = 1)`. A
recursive type that unrolls to a labeled tuple is one everywhere: where a tuple
is taken apart, at `.`, at `...` and by a pattern, and where a value is lifted.
With `type B(a) = (v = [B(a)])`, `[]` is lifted into `(v = [])` at `B(Int)`. So
a type and its unrolling, which are equal, take the same values and give the same
results, and two casts can be one to the meet of their types. Nothing is lifted
into a type that is nothing but labels, such as `type R = (x = R)`: that would
have no end, and the type has no values.

Taking an entry of a tuple type with `..` commutes with unrolling once. For
`type A(t) = (a=A(t)..b, b=t)`, the entry `A(Int)..a` is `A(Int)..b`, hence
`Int`. Finding the head of an alias or an entry must succeed without first
knowing that same head. So `type A = A..b` fails at the definition and
`type A = (a=A..a)` fails at the projection. In `type A = (a=[A..a])`, the
list already gives the entry a head.

`Typ.resolve_entry` finds the head of each entry, or the circle of
projections that needs that head, which gets one error.

A field that refers back to itself below a constructor stays a projection.
For `type T = (a=(T..a,T..a))`, the normal form of the entry is still `T..a`
with the name expanded. Unrolling it once gives the pair. Other projections
reduce to their definitions, even when the definition selects a field of
another recursive type.

The meet of two tuples lines their entries up by what each says of its label
(`TupleEntry.line_up_all`), and then meets their types as any others. An entry
that takes no label takes none for any argument: in `F(?)` with
`type F(a) = (a, Int)` the first entry is `(?)`, and not a `?` that could still
be labeled (`TupleEntry.map_types`).

### Contractive definitions

A definition is *contractive* (Amadio and Cardelli) if looking for its head does
not lead back to it: the head is a type former or another variable. The
reductions on the way are the ones types are compared by: alias expansion,
projection, β, and the unfolding of recursive families. So `type F(a) = F([a])`
is not contractive, nor is `type F(a) = Id(F(a))` where `type Id(t) = t`;
`type F(a) = Id([F(a)])` is. This looks through type functions and projections,
so it says more than a condition on what is written.

`Definition.is_contractive` decides it. A definition that is not contractive is
an error at its name, and reads `?`: "The type T is only defined as itself. For
a type without values, write Void". So every type that has been read has a head,
and nothing after that has a case for one without.

### Comparing recursive types

`Typ.meet` never needs to unroll two uses of *one* family. A parameter
*matters* if the definition uses it outside the family's own recursive calls,
or passes it to a parameter of one that matters: the least such set
(`Definition.uses_of_parameters`). Two uses are the same type exactly when their arguments agree
on the parameters that matter. A difference in one that matters shows at a
finite depth: follow the calls that pass it on to the place that uses it. A
difference in another never shows. So `Ph(Int)` and `Ph(Bool)` are one type
for `type Ph(a) = + A + B(Ph(a))`, and so are `T(Int)` and `T(Bool)` for
`type T(a) = + E + C(T((a, a)))`, whose unrolling never repeats. Of two
arguments that do not matter, the meet keeps one if they are the same or
the other is `?`, and has `?` otherwise.

The same rule applies to each entry separately. For
`type R(a) = (x=[R([a])..x], y=a)`, the argument matters to `R(a)` and
`R(a)..y`. It never appears in the unrolling of `R(a)..x`. So `R(Int)..x`
and `R(Bool)..x` are the same type. A projection from a parameter itself,
such as `a..x`, gets an error from `Kinding` because the type of the
entry cannot be known there.

Any other pair with a recursive type in it is unrolled on both sides, with or
without parameters, and assumed to meet while that goes on (Amadio and
Cardelli). A pair that comes up again is not unrolled again. This is sound
only if a type former was matched in between, and as only contractive types
unroll, one always was. A pair is the same if only the names of variables
bound on the way differ: for `type F(b) = [poly p -> (b, F(p))]` each step
brings a new `p`. And a function hands on `?` to itself for an argument that
does not matter, so no such argument is in either side of a pair.

Two definitions that are written alike, up to the names in them, count as one,
so their uses are compared by the arguments that matter too. Any other two are
unrolled, also if one only has a `?` where the other has `Bool`, or writes out a
step of its recursion.

How a type is written says nothing: a type is what it reduces to. So where the
meet asks whether a type is `?`, or whether a call has come up before, it asks
that of the reduced type. `Const(?, Int)` is a `?`, and `T(Id(a))` hands on `a`.
When checking a deferred application, `Kinding.judge` exposes a hole under
a recursive binder so that `(rec R -> ?)(_)` stays a hole like `?(_)`.

A definition *grows* if an argument that matters comes back to itself with
something around it, as `F(a)` calls `F([a])`. If none does that a comparison
leads to, there are finitely many pairs, and it ends. Otherwise it may not: it
stops after 1,000 heads of growing definitions (`Compare.max_heads`). Then it has
found neither that the two are the same nor that they differ, and the error says
so. Issue #3384 says why there is no simple way to decide this.

Finitely many pairs can still be too many. Two definitions of seven parameters that
call themselves with these in other orders can come up in millions of pairs. So a
comparison also stops after 40,000 uses of definitions that it has met before
(`Compare.max_uses_again`), which takes about a second.

Two consistent types can also be too much to write down together. If
`F(a, b, c, d, e)` calls itself with its parameters in two other orders, and a
second definition does so in others, with a `?` where the first has a type, their
meet is a third definition, and it has to be made for each order again beside
every other. So the meet stops too, after 50 uses of two definitions inside a use
of the same two at other arguments (`Typ.max_orders`). Two orders of three
parameters are decided, of four it depends on the orders, and those of five are not. The types are then not
taken as consistent, with the same error. What is neither a comparison nor a meet
has no limit: it goes into each definition that grows once.

Each pair is settled once in a comparison, so the work is in proportion to
what is written. Records whose fields name other records are written small and
stand for types that are huge: with 8 fields on 5 levels, 40 fields stand for
32,768. For the same reason `Typ.normalize` gives what a name stands for as one
object, however often it is used. A pass over a normalized type should take
each object once: `TypWalk` has the ways to do so, and the list of what goes
through types.

### Non-uniform recursion

Non-uniform parameterized aliases like
`type List(a) = + Nil + Cons(a, List((Int, a)))` use the recursive family
at a *different* type than the outer parameter. Each `Cons`'s
self-application has the form `TypParamAp(Var("List"), Prod(Int, a))` where
the argument is a *transformation* of the parameter, not the parameter
itself. With the higher-kinded representation this is straightforward:
after one unfolding the resulting body has
`TypParamAp(Rec(List, TypAbs(a, …)), Prod(Int, Int))` self-references at
the same `Rec`, applied at the inner argument. Static type-checking
elaborates each nested constructor with its own `TypAp(Cons, …)` wrapper
at the right level, evaluation runs to completion, and re-statics on the
evaluated result produces no marks.

## Modules

A parameterized `type` item of a module is a type member of the module's
signature, whose definition is the type function. See `docs/modules.md` for
signatures; the parameterized-types specifics:

- A type definition means the same inside a module as in an expression:
  `TypeDecl.resolve` gives a `TyAlias`, a module's `type` item and a
  signature's the alias's type function (a
  `TypAbs`-chain over the parameters of a `Param(head, params)` tpat, wrapped
  in `Rec` for self-referential definitions) and its `(Type, …) -> Type`
  kind.
- `M.T(Int)` requires `dot` to bind tighter than the type-level postfix
  `T(args)` (`type_sum_ap`). `Precedence.dot` is set to a smaller (=
  tighter) value than `type_sum_ap` so qualified type access binds first.
- `Kinding.judge` for `Path(Select(_))` and `ProdProjection(_)` resolves the projection
  through `weak_head_normalize` and recurses on the member's definition, so a
  parameterized member has its full `(Type, …) -> Type` kind.
- Constructors declared inside a module are *not* added to the outer ctx. `ctr_ana_typ` already routes constructor
  type-checking through the analysis target's `get_sum_constructors`;
  `Info.get_binding_site` mirrors that path for var-highlight, peeling
  `Arrow` layers (constructor-as-function position) and reading the
  variant's `ann.ids[0]` for the binding-site id.

## Tests

Focused coverage lives in:

- `test/Test_Menhir.re` for `type Option(a)` and `Option(Int)` parsing.
- `test/statics/Test_Statics_Kinds.re` checks that taking an entry commutes
  with unrolling, that reduction of an error-free, hole-free type introduces
  no unknown, and that an alias has the entry error exactly when finding its
  head demands its own entries. Normalization preserves the type and a
  second pass leaves it unchanged. Random chains and circles check for one
  mark per head cycle, on a field of that cycle. The generator covers aliases,
  modules and type functions.
  `Test_Statics_Marks.re` checks that a wrong type keeps its marks in a
  larger type.
- `test/statics/Test_Statics_ParameterizedTypes.re` for kind errors,
  multi-arg applications, arity mismatches, constructor elaboration, and
  curried `abs` aliases.
- `test/statics/Test_Statics_TypeFunctions.re` for type functions against
  the kinds their positions expect, kind errors marked once, applied type
  holes, permuted and duplicate binders, and a constructor name shared by
  two parameterized types.
- `test/statics/Test_Statics_Modules.re` for parameterized type aliases
  exported from a module, including recursive ones
  (`module M = { type L(a) = +Nil + Cons(a, L(a)) }`).
- `test/evaluator/Test_Evaluator_TypAp.re` for the runtime reduction of
  parameterized constructor applications, including non-uniform recursion.
- `test/statics/Test_Statics_ElabTypes.re` for the type of each expression's
  elaboration, found again from the elaborated term, against what statics
  records.
- `test/evaluator/Test_Evaluator_Casts.re` for random values cast from type
  to type, over parameterized and recursive types with `?` in them.
- `test/evaluator/Test_Stepper.re` for programs with parameterized types
  stepped to a value, without a mark on any step the stepper shows.
- `test/Test_Typ.re` for β-normalization and recursive family lookup.
- `test/statics/Test_Statics_ImplicitQuantification.re`,
  `test/evaluator/Test_Evaluator_ImplicitQuantification.re`, and
  `test/Test_ImplicitQuantificationDisplay.re` for implicit quantification
  and its display across inspector, results, stepper, and probes.
- `test/Test_ImplicitQuantificationLaws.re` for its laws on random
  programs: a program means what it does with its quantifiers written out,
  hiding them gives the program back, and a type shown without its `poly`
  reads back as itself.
- `test/statics/Test_Statics_DeferredTypAp.re` for deferred type
  arguments: kinds, arity and kind errors, constructor instantiation,
  exhaustiveness, chained partial application, capture avoidance and
  equality with the expanded type function.
- `test/Test_VarHighlight.re` for var-highlighting of constructors declared
  inside modules.

Useful targeted commands while iterating:

```sh
./run_tests test 'MenhirParser' -q
./run_tests test 'Statics.ParameterizedTypes' -q
./run_tests test 'Statics.DeferredTypAp' -q
./run_tests test 'Evaluator.TypAp' -q
./run_tests test 'Typ.normalize' -q
```
