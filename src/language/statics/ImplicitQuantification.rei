/* Implicit quantification (#1270).

   1. A lowercase type variable that nothing in scope binds, written in an
      annotation, is quantified at the nearest annotated binding:
      - `let x : t = e`, `x` a variable: over the free lowercase variables
        of `t`, so `let id : a -> a = …` means
        `let id : poly a -> a -> a = …`;
      - `let x = e`, `x` a variable and `e` a function literal: over those
        of its parameter annotations, and of the parameters and return
        annotation of the function literals it directly returns (the
        `let f(x : a)(y : b) : c` sugar), so `let swap = fun (p : (a, b))
        -> …` means `let swap = typfun a, b -> fun (p : (a, b)) -> …`.
        A function literal anywhere else quantifies nothing.
      One multi-binder `poly`/`typfun`, binders in order of first
      occurrence. Scoping is lexical: a name bound by an enclosing `poly`,
      `typfun`, alias or implicit quantifier is not quantified again.
   2. An introduction form checked against `poly a -> t` that is not itself a
      `typfun` is checked as `typfun a -> e`. A variable or application
      synthesizes its own `poly` type. An unknown expected type inserts
      nothing.

   A lowercase name counts as a type variable, as in implicit polymorphism's
   written type variables (#2688), unless it is a built-in type's name in the
   wrong case: `int` stays unbound, as the likely typo.

   The inserted `poly` binders, `typfun`s and type applications carry
   implicit ids (`Id.derive_implicit`), which is how the display tells them
   apart from written ones. With the "Implicit quantifiers" setting off it
   hides an implicit `poly` only where it is outermost in a type shown as
   something's type, and every inserted `typfun` and `@<...>` in a term. A
   nested `poly`, and any type in an error message, keeps it. With the setting
   on, all are shown, dimmed. */

/* Rule 1, at a let: [p] with its annotation quantified, if it names the whole
   value. */
let quantify_let_pat: (~ctx: Ctx.t, Pat.t) => Pat.t;

/* Rule 1, at a function literal: whether the definition of a let with
   pattern [p] may be quantified. */
let generalizes: Pat.t => bool;

/* The implicit `typfun`s already around an expression, which bound how often
   a recursive `poly` type is unfolded for it. */
type chain;
let empty_chain: chain;

/* [e], checked against [ana], in the implicit `typfun` it gets by either
   rule, and the chain for its body. [generalize]: [e] defines a let whose
   pattern [generalizes]. */
let wrap_exp:
  (~ctx: Ctx.t, ~ana: Typ.t, ~generalize: bool, ~chain: chain, Exp.t) =>
  option((Exp.t, chain));

/* The context and expected type that an introduction form is checked in where
   [ana] is expected: under all the implicit `typfun`s it gets by rule 2. */
let under_typfuns: (Ctx.t, Typ.t) => (Ctx.t, Typ.t);

/* Whether the module literal [def], checked against [ana], gets an implicit
   `typfun`. One that does exports no type aliases, as under a written
   `typfun`: they may mention its binders, which are out of scope outside
   it. Every place that exports a module literal's aliases asks this. */
let quantifies_module: (~ctx: Ctx.t, ~ana: Typ.t, Exp.t) => bool;

/* Whether a binder was inserted by implicit quantification. */
let is_implicit_tpat: TPat.t => bool;

/* Whether a type application was inserted by elaboration, to instantiate a
   polymorphic constructor. */
let is_implicit_typap: Exp.t => bool;

/* An implicit `poly` that is outermost in a type: its binders and body. */
let split_implicit_poly: Typ.t => option((TPat.t, Typ.t));

/* A type, term or piece of syntax as written, for the setting off: a type
   without its outermost implicit `poly`, a term without the `typfun`s and
   type applications elaboration inserted at any depth. */
let strip_typ: Typ.t => Typ.t;
let strip_exp: Exp.t => Exp.t;
let strip_any: Any.t => Any.t;

/* The type variables rule 1 quantifies over. Exported for the tests. */
let free_tvars: (~ctx: Ctx.t, list(Typ.t)) => list(string);
