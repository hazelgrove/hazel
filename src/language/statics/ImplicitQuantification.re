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
   2. A term checked against `poly a -> t` that is not itself a `typfun` is
      checked as `typfun a -> e` (for the introduction forms below; a
      variable or application synthesizes its own `poly` type). An
      unknown expected type inserts nothing.

   Display, with the "Implicit quantifiers" setting off, hides an implicit
   `poly` only where it is outermost in a type shown as something's type,
   and inserted `typfun`s and `@<...>` type instantiations in terms. Nested
   `poly`s, and any type shown in an error message, keep it (see
   `strip_typ`). With the setting on, inserted `poly`s, `typfun`s, and
   `@<...>` instantiations are shown dimmed.

   The inserted `poly` binders, `typfun`s, and `TypAp` instantiations carry
   implicit ids (`Id.derive_implicit`), which is how the display tells them
   apart from written ones (`strip_typ`, `strip_exp`, `Code.view`, and the
   "Implicit quantifiers" setting). Which names count as type variables agrees
   with implicit polymorphism's written type variables (#2688): lowercase, and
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

let has_implicit_id = (ids: list(Id.t)): bool =>
  switch (ids) {
  | [id, ..._] => Id.is_implicit(id)
  | [] => false
  };

/* Whether a binder was inserted by implicit quantification. */
let is_implicit_tpat = (tp: TPat.t): bool =>
  has_implicit_id(tp.annotation.ids);

/* Whether a type application (`e@<T>`) was inserted by elaboration
   (e.g. polymorphic constructor instantiation) rather than written by the
   user. For polymorphic constructor instantiation, the outer `TypAp` keeps
   the source constructor's id (so probes observe the post-specialization
   value) while the inner `Constructor` carries an implicit id. */
let is_implicit_typap = (e: Exp.t): bool =>
  switch (e.term) {
  | TypAp(fn, _) =>
    has_implicit_id(e.annotation.ids)
    || (
      switch (fn.term) {
      | Constructor(_, _) => has_implicit_id(fn.annotation.ids)
      | Invalid(_)
      | EmptyHole
      | MultiHole(_)
      | DynamicErrorHole(_)
      | Deferral(_)
      | Undefined
      | Atom(_)
      | DrvQuote(_)
      | ListLit(_)
      | Fun(_)
      | TypFun(_)
      | Tuple(_)
      | Label(_)
      | ExplicitNonlabel
      | TupLabel(_)
      | Dot(_)
      | LivelitName(_)
      | Var(_)
      | Let(_)
      | Theorem(_)
      | ProofObject(_)
      | Forall(_)
      | FixF(_)
      | TyAlias(_)
      | Use(_)
      | Ap(_)
      | TypAp(_)
      | DeferredAp(_)
      | If(_)
      | Seq(_)
      | Test(_)
      | HintedTest(_)
      | Filter(_)
      | Closure(_)
      | Cons(_)
      | ListConcat(_)
      | UnOp(_)
      | BinOp(_)
      | BuiltinFun(_)
      | Match(_)
      | TupleExtension(_)
      | Asc(_)
      | Parens(_)
      | Projector(_)
      | Module(_)
      | ModuleExp(_) => false
      }
    )
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | DynamicErrorHole(_)
  | Deferral(_)
  | Undefined
  | Atom(_)
  | DrvQuote(_)
  | ListLit(_)
  | Constructor(_)
  | Fun(_)
  | TypFun(_)
  | Tuple(_)
  | Label(_)
  | ExplicitNonlabel
  | TupLabel(_)
  | Dot(_)
  | LivelitName(_)
  | Var(_)
  | Let(_)
  | Theorem(_)
  | ProofObject(_)
  | Forall(_)
  | FixF(_)
  | TyAlias(_)
  | Use(_)
  | Ap(_)
  | DeferredAp(_)
  | If(_)
  | Seq(_)
  | Test(_)
  | HintedTest(_)
  | Filter(_)
  | Closure(_)
  | Cons(_)
  | ListConcat(_)
  | UnOp(_)
  | BinOp(_)
  | BuiltinFun(_)
  | Match(_)
  | TupleExtension(_)
  | Asc(_)
  | Parens(_)
  | Projector(_)
  | Module(_)
  | ModuleExp(_) => false
  };

/* Whether a type application's head names a type function (`f` in
   `f(Int)`, possibly parenthesized or projected) rather than a type. */
let rec names_type_function = (f: Typ.t): bool =>
  switch (f.term) {
  | Var(_) => true
  | Parens(t)
  | Projector(_, t) => names_type_function(t)
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | List(_)
  | Arrow(_)
  | TypAbs(_)
  | TypParamAp(_)
  | TypTuple(_)
  | Sum(_)
  | Prod(_)
  | ExplicitNonlabel
  | Label(_)
  | TupLabel(_)
  | Rec(_)
  | Poly(_)
  | ProofOf(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_) => false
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
      switch (TyVar.as_written(a)) {
      | Some(name)
          when
            quantifiable(name)
            && !mem(name, bound)
            && !mem(name, found^)
            && Option.is_none(Typ.lookup_written(ctx, a)) =>
        found := [name, ...found^]
      | Some(_)
      | None => ()
      }
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Label(_)
    | ExplicitNonlabel
    | ProofOf(_) => ()
    | Sig(items) => go_sig(bound, items)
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
      if (!names_type_function(f)) {
        go(bound, f);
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
    | Rec(tp, t) =>
      go(List.map(~f=TyVar.written, TPat.tyvars_of(tp)) @ bound, t)
    }
  /* As in Typ.resolve_vars_in_sig, a type member binds its name in its
     definition and subsequent items, and its parameters only in the RHS. */
  and go_sig = (bound, items: list(Sig.t)) =>
    switch (items) {
    | [] => ()
    | [item, ...rest] =>
      switch (item.term) {
      | SigLet(p) =>
        List.iter(~f=go(bound), pat_annotations(p));
        go_sig(bound, rest);
      | SigType(tp, ty) =>
        let (bound, params) =
          switch (TPat.alias_head(tp)) {
          | Some((name, params)) => (
              [TyVar.written(name), ...bound],
              params,
            )
          | None => (bound, [])
          };
        let locals = List.concat_map(params, ~f=TPat.tyvars_of);
        go(List.map(locals, ~f=TyVar.written) @ bound, ty);
        go_sig(bound, rest);
      | Invalid(_)
      | EmptyHole
      | MultiHole(_) => go_sig(bound, rest)
      }
    };
  List.iter(~f=go([]), tys);
  List.rev(found^);
};

/* A binder list for [names], with implicit ids derived from [seed]: a
   single `Var` or a `Tuple` of them, as a written `poly a, b` parses. */
let mk_tpat = (~seed: Id.t, names: list(TyVar.t)): TPat.t => {
  let var = name =>
    IdTagged.mk_internal(
      [
        Id.derive_implicit(~salt="implicit-tvar-" ++ TyVar.show(name), seed),
      ],
      Var(name): TPat.term,
    );
  switch (names) {
  | [name] => var(name)
  | []
  | [_, _, ..._] =>
    IdTagged.mk_internal(
      [Id.derive_implicit(~salt="implicit-tpat", seed)],
      Tuple(List.map(~f=var, names)): TPat.term,
    )
  };
};

/* Whether a let pattern binds the whole value to one name (or `_`),
   looking through parentheses and projectors. Only such a pattern can
   bind a polymorphic value: other patterns can't match a `poly`. */
let rec binds_whole = (p: Pat.t): bool =>
  switch (p.term) {
  | Var(_)
  | Wild => true
  | Parens(p)
  | Projector(_, p) => binds_whole(p)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | ExplicitNonlabel
  | Atom(_)
  | ListLit(_)
  | Constructor(_)
  | Cons(_)
  | Tuple(_)
  | Label(_)
  | TupLabel(_)
  | Ap(_)
  | Asc(_) => false
  };

/* Rule 1, at a let: `let x : t = e` with free lowercase variables in `t`
   becomes `let x : poly a, … -> t = e`, for a pattern that [binds_whole].
   Parentheses and projectors around the annotated pattern are looked
   through: `let (x : t) = e` is quantified as `let x : t = e` is. */
let rec quantify_let_pat = (~ctx: Ctx.t, p: Pat.t): Pat.t =>
  switch (p.term) {
  | Asc(inner, t) when binds_whole(inner) =>
    switch (free_tvars(~ctx, [t])) {
    | [] => p
    | names =>
      let seed = Typ.rep_id(t);
      let poly: Typ.t =
        IdTagged.mk_internal(
          [Id.derive_implicit(~salt="implicit-poly", seed)],
          Poly(mk_tpat(~seed, List.map(~f=TyVar.of_written, names)), t): Typ.term,
        );
      {
        ...p,
        term: Asc(inner, poly),
      };
    }
  | Parens(q) => {
      ...p,
      term: Parens(quantify_let_pat(~ctx, q)),
    }
  | Projector(pr, q) => {
      ...p,
      term: Projector(pr, quantify_let_pat(~ctx, q)),
    }
  | Asc(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | Wild
  | ExplicitNonlabel
  | Atom(_)
  | ListLit(_)
  | Constructor(_)
  | Cons(_)
  | Var(_)
  | Tuple(_)
  | Label(_)
  | TupLabel(_)
  | Ap(_) => p
  };

/* Rule 1, at a function literal: whether the definition of a let with
   pattern [p] may be quantified (`let f = fun (x : a) -> …`): [p] binds
   the whole value and is unannotated (an annotated one is quantified by
   [quantify_let_pat] instead). */
let generalizes = (p: Pat.t): bool => binds_whole(p);

/* The function literal [e] is, looking through parentheses and
   projectors: its parameter pattern and body. */
let rec fun_of = (e: Exp.t): option((Pat.t, Exp.t)) =>
  switch (e.term) {
  | Fun(p, body, _, _) => Some((p, body))
  | Parens(e)
  | Projector(_, e) => fun_of(e)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | DynamicErrorHole(_)
  | Deferral(_)
  | Undefined
  | Atom(_)
  | DrvQuote(_)
  | ListLit(_)
  | Constructor(_)
  | TypFun(_)
  | Tuple(_)
  | Label(_)
  | ExplicitNonlabel
  | TupLabel(_)
  | Dot(_)
  | LivelitName(_)
  | Var(_)
  | Let(_)
  | Theorem(_)
  | ProofObject(_)
  | Forall(_)
  | FixF(_)
  | TyAlias(_)
  | Use(_)
  | Ap(_)
  | TypAp(_)
  | DeferredAp(_)
  | If(_)
  | Seq(_)
  | Test(_)
  | HintedTest(_)
  | Filter(_)
  | Closure(_)
  | Cons(_)
  | ListConcat(_)
  | UnOp(_)
  | BinOp(_)
  | BuiltinFun(_)
  | Match(_)
  | TupleExtension(_)
  | Asc(_)
  | Module(_)
  | ModuleExp(_) => None
  };

/* A function literal's signature, from its parameter pattern and body:
   its parameter annotations, then those of the function literals it
   directly returns, then the return annotation (an ascription on the
   innermost body, as the `let f(x) : t` sugar writes it). */
let rec fun_signature = (p: Pat.t, body: Exp.t): list(Typ.t) =>
  pat_annotations(p) @ returned(body)
and returned = (body: Exp.t): list(Typ.t) =>
  switch (body.term) {
  | Parens(b)
  | Projector(_, b) => returned(b)
  | Fun(p, b, _, _) => fun_signature(p, b)
  | Asc(_, t) => [t]
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | DynamicErrorHole(_)
  | Deferral(_)
  | Undefined
  | Atom(_)
  | DrvQuote(_)
  | ListLit(_)
  | Constructor(_)
  | TypFun(_)
  | Tuple(_)
  | Label(_)
  | ExplicitNonlabel
  | TupLabel(_)
  | Dot(_)
  | LivelitName(_)
  | Var(_)
  | Let(_)
  | Theorem(_)
  | ProofObject(_)
  | Forall(_)
  | FixF(_)
  | TyAlias(_)
  | Use(_)
  | Ap(_)
  | TypAp(_)
  | DeferredAp(_)
  | If(_)
  | Seq(_)
  | Test(_)
  | HintedTest(_)
  | Filter(_)
  | Closure(_)
  | Cons(_)
  | ListConcat(_)
  | UnOp(_)
  | BinOp(_)
  | BuiltinFun(_)
  | Match(_)
  | TupleExtension(_)
  | Module(_)
  | ModuleExp(_) => []
  };

/* A capitalized name is parsed as a constructor, but may refer to a
   bound variable (e.g. a module `module M = ...`). Only treat it as a
   constructor introduction form when no variable binding shadows it. */
let is_bound_var =
    (ctx: Ctx.t, ctr: Constructor.t, ty: option(option(Typ.t))): bool =>
  switch (ty, Ctx.newest_var_or_ctr(ctx, ctr)) {
  | (None, Some(`Var(_))) => true
  | (None, Some(`Ctr(_)) | None)
  | (Some(_), _) => false
  };

/* Rule 2: the introduction forms that are checked against a `poly` type's
   body under an implicit `typfun`, and the empty hole, which stands for
   one (so `let x : a = ?` elaborates as `typfun a -> ?` would). A module
   literal is one too, as its labeled tuple expansion is. Variables,
   applications, ascriptions and the like synthesize a type, which may
   itself be a `poly`; `let`, `if`, `case` and parentheses pass the
   expected type to their parts; a `typfun` is checked against the `poly`
   itself. */
let introduces = (~ctx: Ctx.t, e: Exp.t): bool =>
  switch (e.term) {
  | Fun(_)
  | ListLit(_)
  | Cons(_)
  | Tuple(_)
  | Atom(_)
  | Module(_)
  | EmptyHole => true
  | Constructor(ctr, ty) => !is_bound_var(ctx, ctr, ty)
  | Ap(_, fn, _) =>
    switch (Exp.ctr_name(fn)) {
    | Some(ctr) => !is_bound_var(ctx, ctr, None)
    | None => false
    }
  | Invalid(_)
  | MultiHole(_)
  | DynamicErrorHole(_)
  | Deferral(_)
  | Undefined
  | DrvQuote(_)
  | TypFun(_)
  | Label(_)
  | ExplicitNonlabel
  | TupLabel(_)
  | Dot(_)
  | LivelitName(_)
  | Var(_)
  | Let(_)
  | Theorem(_)
  | ProofObject(_)
  | Forall(_)
  | FixF(_)
  | TyAlias(_)
  | Use(_)
  | TypAp(_)
  | DeferredAp(_)
  | If(_)
  | Seq(_)
  | Test(_)
  | HintedTest(_)
  | Filter(_)
  | Closure(_)
  | ListConcat(_)
  | UnOp(_)
  | BinOp(_)
  | BuiltinFun(_)
  | Match(_)
  | TupleExtension(_)
  | Asc(_)
  | Parens(_)
  | Projector(_)
  | ModuleExp(_) => false
  };

/* An implicit `typfun` around [e]. [depth] counts the implicit `typfun`s
   already around [e] (a term checked against `poly a -> poly b -> t` is
   wrapped twice), so that each gets its own ids. They are derived from
   [e]'s id and [depth], and so are stable across re-runs of the statics. */
let mk_typfun = (~depth: int, names: list(TyVar.t), e: Exp.t): Exp.t => {
  let seed =
    Id.derive(
      ~salt="implicit-depth-" ++ string_of_int(depth),
      Exp.rep_id(e),
    );
  IdTagged.mk_internal(
    [Id.derive_implicit(~salt="implicit-typfun", seed)],
    TypFun(mk_tpat(~seed, names), e, None): Exp.term,
  );
};

let is_unknown = (ctx: Ctx.t, ty: Typ.t): bool =>
  switch (Typ.term_of(Typ.weak_head_normalize(ctx, ty))) {
  | Unknown(_) => true
  | Atom(_)
  | DrvQuoteTy(_)
  | Var(_)
  | List(_)
  | Arrow(_)
  | TypAbs(_)
  | TypParamAp(_)
  | TypTuple(_)
  | Sum(_)
  | Prod(_)
  | ExplicitNonlabel
  | Label(_)
  | TupLabel(_)
  | Parens(_)
  | Projector(_)
  | Rec(_)
  | Poly(_)
  | ProofOf(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_) => false
  };

/* Only consecutive implicit wrappers around the same expression share a
   chain. Remember the recursive binder that exposed each poly. Unrolling
   preserves its id even when a family changes its argument on each step
   (e.g. R(t) = poly a -> R([t])). A plain alias like P(P(Int)) can expose
   the same poly twice without unfolding a recursive binder. */
type chain = {
  depth: int,
  unfolded: list(Id.t),
};
let empty_chain = {
  depth: 0,
  unfolded: [],
};

/* The recursive binder at the head of [ana], through all of its curried
   argument groups (`R(Int)(Bool)`), not just the last one. */
let recursive_binder = (ctx, ana) =>
  Option.map(
    Typ.recursive_binder(Typ.weak_head_normalize(ctx, ana)),
    ~f=TPat.rep_id,
  );

/* The implicit `typfun` to wrap [e] in, checked against [ana] in [ctx]:
   - rule 2, when [ana] is a `poly` over named binders;
   - rule 1, when [generalize] ([e] is the definition of a let whose
     pattern [generalizes]), [ana] is unknown, and [e] is a function
     literal whose signature has free lowercase variables.
   Rule 1 applies only at a let: elsewhere a function literal checked
   against `?` (say, the argument of a function whose parameter is
   unannotated) quantifies nothing, just as an expected `?` inserts
   nothing in rule 2. Quantifying there would hand a `poly` to code that
   can't instantiate it: no static error, and a stuck program. */
let wrap_exp =
    (~ctx: Ctx.t, ~ana: Typ.t, ~generalize: bool, ~chain: chain, e: Exp.t)
    : option((Exp.t, chain)) => {
  let wrap = (unfolded, names) =>
    Some((
      mk_typfun(~depth=chain.depth, names, e),
      {
        depth: chain.depth + 1,
        unfolded,
      },
    ));
  /* Binders that are all names, and distinct: a `poly a, a` is marked
     where it is written, and its implicit `typfun` would be marked again. */
  let named = (tp: TPat.t) => {
    let names = List.filter_map(~f=TPat.tyvar_of_utpat, TPat.binders_of(tp));
    List.length(names) == List.length(TPat.binders_of(tp))
    && !List.contains_dup(names, ~compare=TyVar.compare);
  };
  let rule1 = () =>
    switch (fun_of(e)) {
    | Some((p, body)) when generalize && is_unknown(ctx, ana) =>
      switch (free_tvars(~ctx, fun_signature(p, body))) {
      | [] => None
      | [_, ..._] as names =>
        wrap(chain.unfolded, List.map(~f=TyVar.of_written, names))
      }
    | Some(_)
    | None => None
    };
  /* Checked first: this runs at every expression, and only these can be
     wrapped. */
  !introduces(~ctx, e) && !generalize
    ? None
    : (
      switch (MatchedTyp.poly_pair(ctx, ana)) {
      | Some((Some(tp), body))
          when introduces(~ctx, e) && named(tp) && !Typ.is_syn(body) =>
        switch (recursive_binder(ctx, ana)) {
        | Some(id) when List.mem(chain.unfolded, id, ~equal=Id.equal) => None
        | Some(id) => wrap([id, ...chain.unfolded], TPat.tyvars_of(tp))
        | None => wrap(chain.unfolded, TPat.tyvars_of(tp))
        }
      | Some((Some(_), _)) => None
      /* a synthetic expected type, which poly_pair reads as `poly ? -> ?` */
      | Some((None, _))
      | None => rule1()
      }
    );
};

/* Whether an elaborated term, through parentheses and projectors, is an
   implicit `typfun` that [wrap_exp] inserted. A module literal under one
   exports no type aliases, as under an explicit `typfun`: they may
   mention its binders, which are out of scope outside it. */
let is_implicit_typfun = (e: Exp.t): bool =>
  switch (Exp.strip_wrappers(e).term) {
  | TypFun(tp, _, _) => is_implicit_tpat(tp)
  | Parens(_)
  | Projector(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | DynamicErrorHole(_)
  | Deferral(_)
  | Undefined
  | Atom(_)
  | DrvQuote(_)
  | ListLit(_)
  | Constructor(_)
  | Fun(_)
  | Tuple(_)
  | Label(_)
  | ExplicitNonlabel
  | TupLabel(_)
  | Dot(_)
  | LivelitName(_)
  | Var(_)
  | Let(_)
  | Theorem(_)
  | ProofObject(_)
  | Forall(_)
  | FixF(_)
  | TyAlias(_)
  | Use(_)
  | Ap(_)
  | TypAp(_)
  | DeferredAp(_)
  | If(_)
  | Seq(_)
  | Test(_)
  | HintedTest(_)
  | Filter(_)
  | Closure(_)
  | Cons(_)
  | ListConcat(_)
  | UnOp(_)
  | BinOp(_)
  | BuiltinFun(_)
  | Match(_)
  | TupleExtension(_)
  | Asc(_)
  | Module(_)
  | ModuleExp(_) => false
  };

/* Display. An implicit `poly` that is outermost in a type (looking
   through parentheses and projectors): its binder pattern, and its body. */
let rec split_implicit_poly = (ty: Typ.t): option((TPat.t, Typ.t)) =>
  switch (ty.term) {
  | Parens(t)
  | Projector(_, t) => split_implicit_poly(t)
  | Poly(tp, body) when is_implicit_tpat(tp) => Some((tp, body))
  | Poly(_)
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Var(_)
  | List(_)
  | Arrow(_)
  | TypAbs(_)
  | TypParamAp(_)
  | TypTuple(_)
  | Sum(_)
  | Prod(_)
  | ExplicitNonlabel
  | Label(_)
  | TupLabel(_)
  | Rec(_)
  | ProofOf(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_) => None
  };

/* A type as written, for the setting off: without its outermost implicit
   `poly` (the one a definition's own type carries). An implicit `poly`
   nested inside a type is kept, since hiding it would show a different
   type: `(a -> a, Int)` would read as `poly a -> (a -> a, Int)`. */
let strip_typ = (ty: Typ.t): Typ.t =>
  switch (split_implicit_poly(ty)) {
  | Some((_, body)) => body
  | None => ty
  };

/* A term as written: without the `typfun`s and `@<...>` instantiations
   elaboration inserted (at any depth), and each type in it as [strip_typ]
   shows it. */
let rec strip_exp_f = (continue, e: Exp.t): Exp.t =>
  switch (e.term) {
  | TypFun(tp, body, _) when is_implicit_tpat(tp) =>
    Exp.map_term(~f_exp=strip_exp_f, ~f_typ=strip_typ_f, body)
  | TypAp(fn, _) when is_implicit_typap(e) =>
    let fn = Exp.map_term(~f_exp=strip_exp_f, ~f_typ=strip_typ_f, fn);
    has_implicit_id(e.annotation.ids)
      ? fn
      : {
        ...fn,
        annotation: e.annotation,
      };
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | DynamicErrorHole(_)
  | Deferral(_)
  | Undefined
  | Atom(_)
  | DrvQuote(_)
  | ListLit(_)
  | Constructor(_)
  | Fun(_)
  | TypFun(_)
  | Tuple(_)
  | Label(_)
  | ExplicitNonlabel
  | TupLabel(_)
  | Dot(_)
  | LivelitName(_)
  | Var(_)
  | Let(_)
  | Theorem(_)
  | ProofObject(_)
  | Forall(_)
  | FixF(_)
  | TyAlias(_)
  | Use(_)
  | Ap(_)
  | TypAp(_)
  | DeferredAp(_)
  | If(_)
  | Seq(_)
  | Test(_)
  | HintedTest(_)
  | Filter(_)
  | Closure(_)
  | Cons(_)
  | ListConcat(_)
  | UnOp(_)
  | BinOp(_)
  | BuiltinFun(_)
  | Match(_)
  | TupleExtension(_)
  | Asc(_)
  | Parens(_)
  | Projector(_)
  | Module(_)
  | ModuleExp(_) => continue(e)
  }
/* At the root of a type in a term: its insides are left alone. */
and strip_typ_f = (_continue, ty: Typ.t): Typ.t => strip_typ(ty);

let strip_exp = (e: Exp.t): Exp.t =>
  Exp.map_term(~f_exp=strip_exp_f, ~f_typ=strip_typ_f, e);

let strip_any = (a: Any.t): Any.t =>
  Any.map_term(~f_exp=strip_exp_f, ~f_typ=strip_typ_f, a);
