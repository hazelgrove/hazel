/* Implicit quantification (#1270).

   1. A lowercase type variable that nothing in scope binds, written in an
      annotation, is quantified at the nearest annotated binding:
      - `let x : t = e`, `x` a variable: over the free lowercase variables
        of `t`, so `let id : a -> a = …` means
        `let id : poly a -> a -> a = …`;
      - otherwise, a function literal in synthetic (or unknown-typed)
        position: over those of its parameter annotations, and of the
        parameters and return annotation of the function literals it
        directly returns (the `let f(x : a)(y : b) : c` sugar), so
        `fun (p : (a, b)) -> …` means `typfun a, b -> fun (p : (a, b)) -> …`.
      One multi-binder `poly`/`typfun`, binders in order of first
      occurrence. Scoping is lexical: a name bound by an enclosing `poly`,
      `typfun`, alias or implicit quantifier is not quantified again.
   2. A term checked against `poly a -> t` that is not itself a `typfun` is
      checked as `typfun a -> e` (for the introduction forms below; a
      variable or application synthesizes its own `poly` type). An
      unknown expected type inserts nothing.

   The inserted `poly` binders and `typfun`s carry implicit ids
   (`Id.derive_implicit`), which is how the display tells them apart from
   written ones (`strip_typ`, `strip_exp`, and the "Show implicit
   quantifiers" setting). Which names count as type variables agrees with
   implicit polymorphism's written type variables (#2688): lowercase, and
   not a built-in type's name in the wrong case (`int` stays unbound, as
   the likely typo). */

open Util;

let name_regexp = StringUtil.regexp("^[a-z][A-Za-z0-9_']*$");

let quantifiable = (name: string): bool =>
  StringUtil.match(name_regexp, name)
  && !
       List.exists(Token.base_typs, ~f=t =>
         String.equal(String.lowercase(t), String.lowercase(name))
       );

/* Whether a binder was inserted by implicit quantification. */
let is_implicit_tpat = (tp: TPat.t): bool =>
  switch (tp.annotation.ids) {
  | [id, ..._] => Id.is_implicit(id)
  | [] => false
  };

/* The free quantifiable type variables of [tys], in order of first
   occurrence, that neither [ctx] nor a binder inside the types binds. The
   head of a type application (`f` in `f(Int)`) names a type function, not
   a type, and is left alone, as are expressions inside types. */
let free_tvars = (~ctx: Ctx.t, tys: list(Typ.t)): list(string) => {
  let found = ref([]);
  let mem = (x, xs) => List.mem(xs, x, ~equal=String.equal);
  let rec go = (bound, ty: Typ.t) =>
    switch (ty.term) {
    | Var(a) =>
      if (quantifiable(a)
          && !mem(a, bound)
          && !mem(a, found^)
          && Option.is_none(Ctx.lookup_tvar(ctx, a))) {
        found := [a, ...found^];
      }
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Label(_)
    | ExplicitNonlabel
    | ProofOf(_)
    | Sig(_) => ()
    | List(t)
    | Parens(t)
    | Projector(_, t)
    | TupLabel(_, t)
    | ProdProjection(t, _) => go(bound, t)
    | Arrow(t1, t2)
    | ProdExtension(t1, t2) =>
      go(bound, t1);
      go(bound, t2);
    | TypParamAp(f, arg) =>
      switch (f.term) {
      | Var(_) => ()
      | _ => go(bound, f)
      };
      go(bound, arg);
    | TypTuple(ts)
    | Prod(ts) => List.iter(~f=go(bound), ts)
    | Sum(variants) =>
      List.iter(
        ~f=
          fun
          | ConstructorMap.Variant(_, _, Some(t))
          | BadEntry(t) => go(bound, t)
          | Variant(_, _, None) => (),
        variants,
      )
    | Poly(tp, t)
    | TypAbs(tp, t)
    | Rec(tp, t) => go(TPat.tyvars_of(tp) @ bound, t)
    };
  List.iter(~f=go([]), tys);
  List.rev(found^);
};

/* A binder list for [names], with implicit ids derived from [seed]: a
   single `Var` or a `Tuple` of them, as a written `poly a, b` parses. */
let mk_tpat = (~seed: Id.t, names: list(string)): TPat.t => {
  let var = name =>
    IdTagged.mk_internal(
      [Id.derive_implicit(~salt="implicit-tvar-" ++ name, seed)],
      Var(name): TPat.term,
    );
  switch (names) {
  | [name] => var(name)
  | _ =>
    IdTagged.mk_internal(
      [Id.derive_implicit(~salt="implicit-tpat", seed)],
      Tuple(List.map(~f=var, names)): TPat.term,
    )
  };
};

/* Rule 1, at a let: `let x : t = e` with free lowercase variables in `t`
   becomes `let x : poly a, … -> t = e`. Only a variable (or wildcard) is
   annotated this way; other patterns can't match a `poly` value. */
let quantify_let_pat = (~ctx: Ctx.t, p: Pat.t): Pat.t =>
  switch (p.term) {
  | Asc(inner, t) =>
    switch (Pat.strip_wrappers(inner).term) {
    | Var(_)
    | Wild =>
      switch (free_tvars(~ctx, [t])) {
      | [] => p
      | names =>
        let seed = Typ.rep_id(t);
        let poly: Typ.t =
          IdTagged.mk_internal(
            [Id.derive_implicit(~salt="implicit-poly", seed)],
            Poly(mk_tpat(~seed, names), t): Typ.term,
          );
        {
          ...p,
          term: Asc(inner, poly),
        };
      }
    | _ => p
    }
  | _ => p
  };

/* The annotations of a pattern, left to right. */
let rec pat_annotations = (p: Pat.t): list(Typ.t) =>
  switch (p.term) {
  | Asc(p, t) => pat_annotations(p) @ [t]
  | Parens(p)
  | Projector(_, p)
  | TupLabel(_, p) => pat_annotations(p)
  | Tuple(ps)
  | ListLit(ps) => List.concat_map(~f=pat_annotations, ps)
  | Cons(p1, p2)
  | Ap(p1, p2) => pat_annotations(p1) @ pat_annotations(p2)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | Wild
  | ExplicitNonlabel
  | Atom(_)
  | Constructor(_)
  | Var(_)
  | Label(_) => []
  };

/* A function literal's signature: its parameter annotations, then those of
   the function literals it directly returns, then the return annotation
   (an ascription on the innermost body, as the `let f(x) : t` sugar
   writes it). */
let rec fun_signature = (e: Exp.t): list(Typ.t) =>
  switch (e.term) {
  | Fun(p, body, _, _) => pat_annotations(p) @ returned(body)
  | _ => []
  }
and returned = (body: Exp.t): list(Typ.t) =>
  switch (body.term) {
  | Parens(b) => returned(b)
  | Fun(_) => fun_signature(body)
  | Asc(_, t) => [t]
  | _ => []
  };

let mk_typfun = (~seed: Id.t, tp: TPat.t, e: Exp.t): Exp.t =>
  IdTagged.mk_internal(
    [Id.derive_implicit(~salt="implicit-typfun", seed)],
    TypFun(tp, e, None): Exp.term,
  );

/* Rule 2: the introduction forms that are checked against a `poly` type's
   body under an implicit `typfun`. Variables, applications, ascriptions
   and the like synthesize a type, which may itself be a `poly`; `let`,
   `if`, `case` and parentheses pass the expected type to their parts;
   holes fit any type. */
let introduces = (e: Exp.t): bool =>
  switch (e.term) {
  | Fun(_)
  | ListLit(_)
  | Cons(_)
  | Tuple(_)
  | Atom(_)
  | Ap(_, {term: Constructor(_), _}, _) => true
  | _ => false
  };

/* The implicit `typfun` to wrap [e] in, checked against [ana] in [ctx]:
   rule 2 when [ana] is a `poly` over named binders, else rule 1 for a
   function literal whose expected type is unknown. */
let wrap_exp = (~ctx: Ctx.t, ~ana: Typ.t, e: Exp.t): option(Exp.t) => {
  let named = (tp: TPat.t) =>
    List.for_all(
      ~f=b => Option.is_some(TPat.tyvar_of_utpat(b)),
      TPat.binders_of(tp),
    );
  let seed = Exp.rep_id(e);
  /* Checked first: this runs at every expression, and only these forms
     can be wrapped. */
  !introduces(e)
    ? None
    : (
      switch (MatchedTyp.poly_pair(ctx, ana)) {
      | Some((Some(tp), body)) =>
        switch (Typ.term_of(body)) {
        | Unknown(SynSwitch) => None
        | _ when named(tp) =>
          Some(mk_typfun(~seed, mk_tpat(~seed, TPat.tyvars_of(tp)), e))
        | _ => None
        }
      | _ =>
        switch (Typ.term_of(Typ.weak_head_normalize(ctx, ana)), e.term) {
        | (Unknown(_), Fun(_)) =>
          switch (free_tvars(~ctx, fun_signature(e))) {
          | [] => None
          | names => Some(mk_typfun(~seed, mk_tpat(~seed, names), e))
          }
        | _ => None
        }
      }
    );
};

/* Display: remove the implicit quantifiers, for showing a type or term as
   the user wrote it (the setting off). */
let rec strip_typ = (ty: Typ.t): Typ.t =>
  Typ.map_term(~f_typ=strip_typ_f, ty)
and strip_typ_f = (continue, ty: Typ.t): Typ.t =>
  switch (ty.term) {
  | Poly(tp, body) when is_implicit_tpat(tp) => strip_typ(body)
  | _ => continue(ty)
  };

let rec strip_exp_f = (continue, e: Exp.t): Exp.t =>
  switch (e.term) {
  | TypFun(tp, body, _) when is_implicit_tpat(tp) =>
    Exp.map_term(~f_exp=strip_exp_f, ~f_typ=strip_typ_f, body)
  | _ => continue(e)
  };

let strip_exp = (e: Exp.t): Exp.t =>
  Exp.map_term(~f_exp=strip_exp_f, ~f_typ=strip_typ_f, e);

let strip_any = (a: Any.t): Any.t =>
  Any.map_term(~f_exp=strip_exp_f, ~f_typ=strip_typ_f, a);

/* For showing an implicit quantifier marked as such (the setting on): the
   binder names of an outermost implicit `poly`, and its body. */
let rec split_implicit_poly = (ty: Typ.t): option((list(string), Typ.t)) =>
  switch (ty.term) {
  | Parens(t) => split_implicit_poly(t)
  | Poly(tp, body) when is_implicit_tpat(tp) =>
    Some((TPat.tyvars_of(tp), body))
  | _ => None
  };
