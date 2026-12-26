/* Implicit quantification (#1270).

   1. A lowercase type variable that nothing in scope binds is quantified by
      the binding whose annotation it is written in ([bound_here]):
      - `let x : t = e`, `module x : t = e` and the line `let x : t` of a
        signature: over those of `t`, so `let id : a -> a = …` means
        `let id : poly a -> a -> a = …`;
      - `let x = e`, where `e` is a function literal: over those of its header,
        which are its parameter annotations, those of the function literals it
        directly returns, and the return annotation (`let f(x : a)(y : b) : c`
        is sugar for such a literal). So `let swap = fun (p : (a, b)) -> …`
        means `let swap = typfun a, b -> fun (p : (a, b)) -> …`. An annotation
        deeper in the body does not count, as it would change how many types
        `x` takes, and a function literal anywhere else quantifies nothing.
      There is one `poly` or `typfun`, with the names in the order in which
      they first occur. Scoping is lexical: a name that is bound around the
      annotation is not quantified again.
   2. A form whose own type is never a `poly`, such as a function or a list,
      checked against `poly a -> t`, is checked as `typfun a -> e`. A variable
      or application synthesizes its own type, which can be a `poly`. An
      unknown expected type inserts nothing.
      `let`, `type`, `if`, `case` and parentheses pass the `poly` on to the
      part that their type is that of, so that `if b then id else fun x -> x`
      has a `typfun` in the last part only. But where another part uses one of
      its names, the `typfun` goes around the whole form ([place]).
   3. The type variables of an annotation, those of its outermost `poly`
      (written, or put in by rule 1), can be named in the whole definition that
      it annotates. What binds the name again further in hides it: a written
      `typfun` or `type`, or the outermost `poly` of an annotation, in the
      definition that one annotates.
      `poly a -> poly b -> t` counts as one `poly`. If the annotation and the
      definition are both written as tuples, each entry of the one annotates
      that of the other. A `poly` further inside, or behind an alias, or that
      of a signature's line for an item of the module, names nothing in the
      definition: the binder of its `typfun` has a name that nobody can write.
      Where the definition writes `typfun b` for `poly a`, it calls the variable
      `b`, and `a` is an error that says so.

   A lowercase name counts as a type variable, as in implicit polymorphism's
   written type variables (#2688), unless it is a built-in type's name in the
   wrong case: `int` stays unbound, as the likely typo.

   The inserted `poly` binders, `typfun`s and type applications carry
   implicit ids (`Id.derive_implicit`), which is how the display tells them
   apart from written ones. With the "Implicit quantifiers" setting off it
   hides every inserted `typfun` and `@<...>` in a term, and an implicit `poly`
   where it is outermost in a type shown as something's type and the type does
   not read as another one without it ([display]). A
   nested `poly`, and any type in an error message, keeps it. With the setting
   on, all are shown, dimmed. */

/* A variable, and its place in the program: where the annotation first writes it.
   The inserted binder carries it (IdTagged.place), as does that of a `typfun`
   that rule 2 puts in for the same variable, so a type variable that nobody
   wrote a binder for is shown and found by the place where it is written. */
type variable = (TyVar.t, Id.t);

/* Rule 1: what a binding with this pattern quantifies over, and where. It looks
   only at what is written and what is in scope. [def] is the definition, which
   a line of a signature has none of. */
type quantified =
  | Nothing
  /* A `poly` around the annotation. */
  | Annotation(list(variable))
  /* A `typfun` around the definition. */
  | Definition(list(variable));
let bound_here: (~ctx: Ctx.t, ~def: option(Exp.t), Pat.t) => quantified;

/* Rule 1, done: the pattern with its annotation quantified, and the names that
   the definition is quantified over. */
let quantify_pat:
  (~ctx: Ctx.t, ~def: Exp.t=?, Pat.t) => (Pat.t, list(variable));

/* Typ.resolve_vars for a type that the user wrote, in which each `let` line of
   a signature quantifies its own names. */
let resolve_written: (Ctx.t, Typ.t) => Typ.t;

/* What rule 3 lets a place name: the variables of the annotation of the
   innermost definition around it, up to where something written binds the name
   again, which ctx tells. */
type scope;
let empty_scope: scope;

/* The scope in a definition annotated with a type that stands in ctx, and that
   in a part of it: to be asked at every expression, on the way in. */
let annotate: (Ctx.t, Typ.t, Exp.t) => scope;
let enter: (scope, Exp.t) => scope;

/* What a pattern annotates the definition with, `?` where it does not. */
let written_type: Pat.t => Typ.t;

/* The ctx for the body of a written `typfun` that is checked against a `poly`
   with the binders [expected]: a variable of the annotation that the `typfun`
   calls otherwise cannot be named by the annotation's name, which means nothing
   else there either. It is `?` where the `typfun` is unfinished. */
let call_otherwise: (Ctx.t, scope, ~expected: TPat.t, TPat.t) => Ctx.t;

/* Whether an implicit `typfun` in ctx binds a variable called this that cannot be
   named, as the `poly` is not outermost in the annotation or not written there:
   writing the `typfun` gives it the name. */
let is_left_out: (Ctx.t, string) => bool;

/* The implicit `typfun`s already around an expression, which bound how often
   a recursive `poly` type is unfolded for it. */
type chain;
let empty_chain: chain;

/* [e], checked against [ana], in the implicit `typfun` it gets by either
   rule, and the chain for its body. [own]: what the binding that [e] defines
   quantifies it over. [scope]: that of the annotations [e] is in. */
let wrap_exp:
  (
    ~ctx: Ctx.t,
    ~ana: Typ.t,
    ~own: list(variable),
    ~scope: scope,
    ~chain: chain,
    Exp.t
  ) =>
  option((Exp.t, chain));

/* The context and expected type that an introduction form is checked in where
   [ana] is expected: under all the implicit `typfun`s it gets by rule 2. */
let under_typfuns: (Ctx.t, Typ.t) => (Ctx.t, Typ.t);

/* Whether the module literal [def], checked against [ana], gets an implicit
   `typfun`. One that does exports no type aliases, as under a written
   `typfun`: they may mention its binders, which are out of scope outside
   it. Every place that exports a module literal's aliases asks this. */
let quantifies_module: (~ctx: Ctx.t, ~ana: Typ.t, Exp.t) => bool;

/* Whether a node with these ids is nowhere in the program, as statics made it
   there. */
let has_implicit_id: list(Id.t) => bool;

/* Whether a binder was inserted by implicit quantification. */
let is_implicit_tpat: TPat.t => bool;

/* Whether a type application was inserted by elaboration, to instantiate a
   polymorphic constructor. */
let is_implicit_typap: Exp.t => bool;

/* An implicit `poly` that is outermost in a type: its binders and body. */
let split_implicit_poly: Typ.t => option((TPat.t, Typ.t));

/* A type as it is displayed (Typ.as_displayed), with its outermost implicit
   `poly`, if it has one, hidden or not. All that shows a type asks this. */
type displayed =
  /* The binders and the rest, to be shown alone. */
  | Hidden(TPat.t, Typ.t)
  /* The whole type, and its split_implicit_poly. */
  | Shown(Typ.t, option((TPat.t, Typ.t)));

/* With [hide], the `poly` is hidden where the rest reads as the same type: the
   names that rule 1 would quantify in it, in [ctx], where the type is shown, are
   those the `poly` binds, in the same order (not so for `a -> a` where
   `type a = Int`, for `Int -> Int`, which has no `a`, nor beside a variable of an
   implicit `typfun` that has no name there), nothing polymorphic is left (the
   `poly a -> a -> b` in `poly b -> poly a -> a -> b` would seem to take `a`
   first), and the types it is shown [beside] have an implicit `poly` with the
   same names in the same order (`a -> b -> a` and `b -> a -> b` take their
   type arguments in different orders). */
let display: (~hide: bool, ~beside: list(Typ.t)=?, Ctx.t, Typ.t) => displayed;

/* The body of an implicit `typfun`. */
let split_implicit_typfun: Exp.t => option(Exp.t);

/* What an expected type is under its outermost implicit `poly`s, reduced to
   its head, and the ctx there. */
let under_implicit_polys: (Ctx.t, Typ.t) => (Ctx.t, Typ.t);

/* A type, term or piece of syntax as written, for the setting off: a type
   without its outermost implicit `poly`, a term without the `typfun`s and
   type applications elaboration inserted at any depth. */
let strip_typ: Typ.t => Typ.t;
let strip_exp: Exp.t => Exp.t;
let strip_any: Any.t => Any.t;

/* How to write [e], a polymorphic value of type [syn], where [ana] is expected
   and [e] alone does not fit: `id@<Int>` for `id` in `id(1)`. Which types to
   write only the user knows, so Int stands for each, but a variable that has
   its name in scope for itself, as a recursive call needs it. None if no type arguments
   can make it fit, or if another `poly` is expected. */
let example_instantiation:
  (Ctx.t, Exp.t, ~ana: Typ.t, ~syn: Typ.t) => option(string);

/* The type variables rule 1 quantifies over, each with its place. Exported for the tests. */
let free_tvars: (~ctx: Ctx.t, list(Typ.t)) => list((string, Id.t));
