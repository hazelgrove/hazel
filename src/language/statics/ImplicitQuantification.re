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

/* Asked of the binders, as a list of them may be made anew where two types
   meet (Typ.shared_binders). */
let is_implicit_tpat = (tp: TPat.t): bool =>
  List.for_all(TPat.binders_of(tp), ~f=b =>
    has_implicit_id(b.annotation.ids)
  );

/* An inserted instantiation of a polymorphic constructor keeps the source
   constructor's id on the `TypAp`, so that probes observe the specialized
   value, and has an implicit id on the `Constructor` inside it. */
let is_implicit_typap = (e: Exp.t): bool =>
  switch (e.term) {
  | TypAp(fn, _) =>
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
    | LabelLit(_)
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
  | LabelLit(_)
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

/* Whether a type is just a name, possibly parenthesized or projected. As
   the head of a type application (`f` in `f(Int)`) it names a type
   function, and before a dot (`m` in `m.t`) a module, not a type. */
let rec is_name = (f: Typ.t): bool =>
  switch (f.term) {
  | Var(_) => true
  | Parens(t)
  | Projector(_, t) => is_name(t)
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
  | Deferral
  | Label(_)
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
  | Projector(_, p) => pat_annotations(p)
  | Tuple(entries) =>
    List.concat_map(entries, ~f=entry =>
      pat_annotations(TupleEntry.value(entry))
    )
  | ListLit(ps) => List.concat_map(~f=pat_annotations, ps)
  | Cons(p1, p2)
  | Ap(p1, p2) => pat_annotations(p1) @ pat_annotations(p2)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | Wild
  | Atom(_)
  | LabelLit(_)
  | Constructor(_)
  | Var(_) => []
  };

/* The free quantifiable type variables of [tys], in order of first
   occurrence, that neither [ctx] nor a binder inside the types binds. The
   type function in `f(Int)` and the module in `m.t` are not types, and are
   left alone, as are expressions inside types. So is a signature: each of its
   `let` lines quantifies its own (resolve_written), and a name that nothing
   binds in one of its `type` members is an error there. */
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
            && Option.is_none(Ctx.lookup_in_term(ctx, a)) =>
        found := [name, ...found^]
      | Some(_)
      | None => ()
      }
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Deferral
    | Label(_)
    | ProofOf(_)
    | Sig(_) => ()
    | List(t)
    | Parens(t)
    | Projector(_, t) => go(bound, t)
    | ProdProjection(t, _) =>
      if (!is_name(t)) {
        go(bound, t);
      }
    | Arrow(t1, t2)
    | ProdExtension(t1, t2) =>
      go(bound, t1);
      go(bound, t2);
    | TypParamAp(f, arg) =>
      if (!is_name(f)) {
        go(bound, f);
      };
      go(bound, arg);
    | TypTuple(ts) => List.iter(~f=go(bound), ts)
    | Prod(entries) =>
      List.iter(entries, ~f=entry => go(bound, TupleEntry.value(entry)))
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

/* What a binding's pattern says of the value that it names. */
type annotated =
  | By(Typ.t)
  | Not
  /* It takes the value apart, which a value of a `poly` type can't be. */
  | No_name;

/* `x`, `_`, or either annotated, looking through parentheses and projectors:
   `let (x : t) = e` is read as `let x : t = e`. The type that the line of a
   signature gives an item of a module is put on it with an implicit id
   (ModuleHelpers.modlet_pat), and is no annotation of the item. */
let rec annotated = (p: Pat.t): annotated =>
  switch (p.term) {
  | Var(_)
  | Wild => Not
  | Parens(p)
  | Projector(_, p) => annotated(p)
  | Asc(inner, t) =>
    switch (annotated(inner)) {
    | Not => has_implicit_id(p.annotation.ids) ? Not : By(t)
    | By(_)
    | No_name => No_name
    }
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | Atom(_)
  | ListLit(_)
  | Constructor(_)
  | Cons(_)
  | Tuple(_)
  | LabelLit(_)
  | Ap(_) => No_name
  };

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
  | LabelLit(_)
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
  | LabelLit(_)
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

type quantified =
  | Nothing
  | Annotation(list(TyVar.t))
  | Definition(list(TyVar.t));

let bound_here = (~ctx: Ctx.t, ~def: option(Exp.t), p: Pat.t): quantified => {
  let free = tys => free_tvars(~ctx, tys) |> List.map(~f=TyVar.of_written);
  switch (annotated(p)) {
  | By(t) =>
    switch (free([t])) {
    | [] => Nothing
    | [_, ..._] as names => Annotation(names)
    }
  | Not =>
    switch (Option.bind(def, ~f=fun_of)) {
    | Some((p, body)) =>
      switch (free(fun_signature(p, body))) {
      | [] => Nothing
      | [_, ..._] as names => Definition(names)
      }
    | None => Nothing
    }
  | No_name => Nothing
  };
};

/* [p] with its annotation quantified over [names]. */
let rec quantify_annotation = (names: list(TyVar.t), p: Pat.t): Pat.t =>
  switch (p.term) {
  | Asc(inner, t) =>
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
  | Parens(q) => {
      ...p,
      term: Parens(quantify_annotation(names, q)),
    }
  | Projector(pr, q) => {
      ...p,
      term: Projector(pr, quantify_annotation(names, q)),
    }
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | Wild
  | Atom(_)
  | ListLit(_)
  | Constructor(_)
  | Cons(_)
  | Var(_)
  | Tuple(_)
  | LabelLit(_)
  | Ap(_) => p
  };

let quantify_pat = (~ctx: Ctx.t, ~def=?, p: Pat.t): (Pat.t, list(TyVar.t)) =>
  switch (bound_here(~ctx, ~def, p)) {
  | Nothing => (p, [])
  | Annotation(names) => (quantify_annotation(names, p), [])
  | Definition(names) => (p, names)
  };

let resolve_written = (ctx: Ctx.t, ty: Typ.t): Typ.t =>
  Typ.resolve_vars(
    ~on_line=(ctx, p) => fst(quantify_pat(~ctx, p)),
    ctx,
    ty,
  );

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

/* Whether a constructor has the type [ana] as it is. */
let ctr_has_type = (ctx: Ctx.t, ctr: Constructor.t, ty, ana: Typ.t): bool => {
  let (typ, marks) = ConstructorStaticsHelpers.exp_typ(ctx, ctr, ana, ty);
  List.is_empty(marks) && Typ.is_consistent(ctx, ana, typ);
};

/* Outermost `poly` binders of an annotation, which are in scope in the
   annotated definition or expression and shadow outer type variables there. */
let rec outer_poly_binders = (t: Typ.t): list(TyVar.t) =>
  switch (t.term) {
  | Parens(t)
  | Projector(_, t) => outer_poly_binders(t)
  | Poly(tp, body) => TPat.tyvars_of(tp) @ outer_poly_binders(body)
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
  | Deferral
  | Label(_)
  | Rec(_)
  | ProofOf(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_) => []
  };

let mpat_annotation = (mp: MPat.t): option(Typ.t) =>
  switch (mp.term) {
  | Asc(_, t) => Some(t)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | Var(_) => None
  };

/* Where the names of a definition's annotation are used: whether one of [names]
   is free in [part]. A type that is declared in a module counts as a use of
   its name, wherever it is. */
let mentions = (names: list(TyVar.t), part: Any.t): bool => {
  let found = ref(false);
  let bound_by = tp => TPat.tyvars_of(tp);
  let pat_poly_binders = p =>
    switch (annotated(p)) {
    | By(t) => outer_poly_binders(t)
    | Not
    | No_name => []
    };
  let mpat_poly_binders = mp =>
    Option.value_map(
      mpat_annotation(mp),
      ~default=[],
      ~f=outer_poly_binders,
    );
  let look = (names, xs) =>
    if (List.exists(xs, ~f=List.mem(names, ~equal=TyVar.equal))) {
      found := true;
    };
  let rec go = (~except=[], names, part: Any.t) => {
    let names =
      List.filter(names, ~f=x => !List.mem(except, x, ~equal=TyVar.equal));
    if (! found^ && !List.is_empty(names)) {
      ignore(
        Any.map_term(
          ~f_exp=in_exp(names),
          ~f_typ=
            (_, t) => {
              look(names, Typ.free_vars(Typ.desugar_sig(Ctx.empty, t)));
              t;
            },
          ~f_tpat=
            (_, tp) => {
              look(names, bound_by(tp));
              tp;
            },
          part,
        ),
      );
    };
  }
  and in_exp = (names, continue, e) =>
    switch (e.term) {
    | TypFun(tp, body, _) =>
      go(~except=bound_by(tp), names, Exp(body));
      e;
    | TyAlias(tp, def, body) =>
      let (head, params) =
        switch (TPat.head_of(tp)) {
        | Some((head, _, params)) => (
            [head],
            List.concat_map(params, ~f=bound_by),
          )
        | None => ([], [])
        };
      go(~except=head @ params, names, Typ(def));
      go(~except=head, names, Exp(body));
      e;
    | Asc(inner, t) =>
      go(names, Typ(t));
      go(~except=outer_poly_binders(t), names, Exp(inner));
      e;
    | Let(p, def, body) =>
      go(names, Pat(p));
      go(~except=pat_poly_binders(p), names, Exp(def));
      go(names, Exp(body));
      e;
    | ModuleExp(mp, def, body) =>
      go(names, MPat(mp));
      go(~except=mpat_poly_binders(mp), names, Exp(def));
      go(names, Exp(body));
      e;
    | Module(items) =>
      let _ =
        List.fold(items, ~init=names, ~f=(names, item: Mod.t) =>
          switch (item.term) {
          | ModType(tp, def) =>
            let (head, params) =
              switch (TPat.head_of(tp)) {
              | Some((head, _, params)) => (
                  [head],
                  List.concat_map(params, ~f=bound_by),
                )
              | None => ([], [])
              };
            go(~except=head @ params, names, Typ(def));
            List.filter(names, ~f=x =>
              !List.mem(head, x, ~equal=TyVar.equal)
            );
          | ModLet(p, def) =>
            go(names, Pat(p));
            go(~except=pat_poly_binders(p), names, Exp(def));
            names;
          | ModuleMod(mp, def) =>
            go(names, MPat(mp));
            go(~except=mpat_poly_binders(mp), names, Exp(def));
            names;
          | ModExp(e) =>
            go(names, Exp(e));
            names;
          | MultiHole(tms) =>
            List.iter(tms, ~f=go(names));
            names;
          | Invalid(_)
          | EmptyHole => names
          }
        );
      e;
    /* None of these binds a type variable. */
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
    | LabelLit(_)
    | Dot(_)
    | LivelitName(_)
    | Var(_)
    | Theorem(_)
    | ProofObject(_)
    | Forall(_)
    | FixF(_)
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
    | Parens(_)
    | Projector(_) => continue(e)
    };
  go(names, part);
  found^;
};

/* Rule 2: where the implicit `typfun` goes for a form that is checked against
   a `poly`. */
type place =
  /* Around the form. Its own type is never a `poly`, so that it could not be
     right without the `typfun`. */
  | Around
  /* Wherever the part that the `poly` is passed on to has it, if it is passed
     on at all: these are the other parts. Where one of them mentions a
     variable of the `poly`, that has to be in scope there, and so the `typfun`
     goes around the form after all. */
  | Inside(list(Any.t));

let place = (~ctx: Ctx.t, ~ana: Typ.t, e: Exp.t): place =>
  switch (e.term) {
  | Fun(_)
  | DeferredAp(_)
  | Atom(_)
  | UnOp(_)
  | BinOp(_)
  | ListLit(_)
  | Cons(_)
  | ListConcat(_)
  | Tuple(_)
  | TupleExtension(_)
  | Module(_)
  | DrvQuote(_)
  | ProofObject(_)
  | Forall(_) => Around
  /* stands for any of them: `let x : a = ?` elaborates as `typfun a -> ?` */
  | EmptyHole => Around
  /* A constructor that is not applied has a `poly` type, its schema, and gets a
     `typfun` only where that is not the expected one: `None` is a
     `poly a -> Option(a)`, and no `poly a -> Option([a])`. */
  | Constructor(ctr, ty) =>
    !is_bound_var(ctx, ctr, ty) && !ctr_has_type(ctx, ctr, ty, ana)
      ? Around : Inside([])
  /* Applied, it makes a value of a sum type, also if its type arguments are
     written. A function can return a `poly`. */
  | Ap(_, fn, _) =>
    let fn =
      switch (Exp.strip_wrappers(fn).term) {
      | TypAp(fn, _) => fn
      /* Any other form, one added later too, is itself what is applied, and
         ctr_name says of each whether it is a constructor. */
      | _ => fn
      };
    switch (Exp.ctr_name(fn)) {
    | Some(ctr) when !is_bound_var(ctx, ctr, None) => Around
    | Some(_)
    | None => Inside([Exp(e)])
    };
  /* pass the `poly` on to a part, which is asked in turn */
  | Let(p, def, _) =>
    Inside([Exp(Exp.fresh(Let(p, def, Exp.fresh(EmptyHole))))])
  | Theorem(p, def, _) => Inside([Pat(p), Exp(def)])
  /* A declared `a` is not the variable `a` of the `poly`, and hides it. */
  | TyAlias(tp, def, _) =>
    let declared: list(Any.t) =
      switch (TPat.head_of(tp)) {
      | Some((_, head, _)) => [TPat(head)]
      | None => []
      };
    let line = Exp.fresh(TyAlias(tp, def, Exp.fresh(EmptyHole)));
    Inside(declared @ [Exp(line)]);
  | Use(t, _) => Inside([Typ(t)])
  | ModuleExp(mp, def, _) =>
    Inside([Exp(Exp.fresh(ModuleExp(mp, def, Exp.fresh(EmptyHole))))])
  | If(cond, _, _) => Inside([Exp(cond)])
  | Match(scrut, rules) =>
    Inside([Exp(scrut), ...List.map(rules, ~f=((p, _)): Any.t => Pat(p))])
  | Seq(first, _) => Inside([Exp(first)])
  | Filter(Filter({ pat, _ }), _) => Inside([Exp(pat)])
  | Filter(Residue(_), _)
  | Parens(_)
  | Projector(_) => Inside([])
  /* the `typfun` itself */
  | TypFun(_) => Inside([])
  /* have the type of something else, which can be a `poly` */
  | Var(_)
  | BuiltinFun(_)
  | LivelitName(_)
  | Dot(_)
  | TypAp(_)
  | Asc(_)
  | FixF(_)
  | Closure(_)
  /* have an unknown type, which fits a `poly` */
  | Invalid(_)
  | MultiHole(_)
  | DynamicErrorHole(_)
  | Undefined
  /* A test is never a `poly`, but under a `typfun` it would not be run. */
  | Test(_)
  | HintedTest(_) => Inside([Exp(e)])
  /* no terms of their own, but parts of a tuple or an application */
  | LabelLit(_)
  | Deferral(_) => Inside([])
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

/* Rule 2: the implicit `typfun` that an introduction form checked against
   [ana] gets, as its binders, the type the form is then checked against and
   the chain with it added. The binders are all names, distinct and none of a
   base type: a `poly a, a` or `poly Int` is marked where it is written, and its
   `typfun` would be marked again. None too for an unknown [ana], which poly_pair may read as
   `poly ? -> ?`. */
let expected_typfun =
    (~ctx: Ctx.t, ~ana: Typ.t, ~chain: chain)
    : option((TPat.t, Typ.t, chain)) =>
  switch (MatchedTyp.poly_pair(ctx, ana)) {
  | Some((Some(tp), body)) =>
    let names = TPat.tyvars_of(tp);
    let named =
      List.length(names) == List.length(TPat.binders_of(tp))
      && !List.contains_dup(names, ~compare=TyVar.compare)
      && !List.exists(names, ~f=Ctx.is_base_typ);
    let binder = recursive_binder(ctx, ana);
    let unfolds_again =
      Option.exists(binder, ~f=List.mem(chain.unfolded, ~equal=Id.equal));
    named && !Typ.is_syn(body) && !unfolds_again
      ? Some((
          tp,
          body,
          {
            depth: chain.depth + 1,
            unfolded: Option.to_list(binder) @ chain.unfolded,
          },
        ))
      : None;
  | Some((None, _))
  | None => None
  };

let under_typfuns = (ctx: Ctx.t, ana: Typ.t): (Ctx.t, Typ.t) => {
  let rec go = (chain, ctx, ana) =>
    switch (expected_typfun(~ctx, ~ana, ~chain)) {
    | Some((tp, body, chain)) =>
      let (ctx, _, body) = Typ.under_binder(ctx, tp, body);
      go(chain, ctx, body);
    | None => (ctx, ana)
    };
  go(empty_chain, ctx, ana);
};

type binders = Id.Map.t(TyVar.t);
let no_binders: binders = Id.Map.empty;
let union_binders = (a: binders, b: binders): binders =>
  Id.Map.fold(b, ~init=a, ~f=(~key, ~data, acc) =>
    Id.Map.set(acc, ~key, ~data)
  );
let shadow_binders = (binders: binders, tp: TPat.t): binders => {
  let shadowed =
    List.map(TPat.tyvars_of(tp), ~f=x =>
      TyVar.of_written(TyVar.written(x))
    );
  Id.Map.filter(binders, ~f=name =>
    !List.mem(shadowed, name, ~equal=TyVar.equal)
  );
};

let annotation_binders = (ty: Typ.t): binders => {
  let ids = ref(no_binders);
  ignore(
    Typ.map_term(
      ~f_tpat=
        (continue, tp) => {
          let id = TPat.rep_id(tp);
          switch (TPat.tyvar_of_utpat(tp)) {
          | Some(x) when !Id.equal(id, Id.invalid) =>
            ids :=
              Id.Map.set(
                ids^,
                ~key=id,
                ~data=TyVar.of_written(TyVar.written(x)),
              )
          | Some(_)
          | None => ()
          };
          continue(tp);
        },
      ~f_typ=
        (continue, t) =>
          switch (t.term) {
          /* those of a line are not in scope in the module's items */
          | Sig(_) => t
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
          | Deferral
          | Label(_)
          | Rec(_)
          | Poly(_)
          | ProofOf(_)
          | ProdProjection(_)
          | ProdExtension(_)
          | Parens(_)
          | Projector(_) => continue(t)
          },
      ty,
    ): Typ.t,
  );
  ids^;
};

/* All non-implicit annotations written in [p]. An implicit `Asc` is one
   that a signature's line gave an item of a module (ModuleHelpers.modlet_pat),
   whose binders are not in scope in the item. */
let rec written_pat_annotations = (p: Pat.t): list(Typ.t) =>
  switch (p.term) {
  | Asc(inner, t) =>
    let rest = written_pat_annotations(inner);
    has_implicit_id(p.annotation.ids) ? rest : [t, ...rest];
  | Parens(p)
  | Projector(_, p) => written_pat_annotations(p)
  | Tuple(entries) =>
    List.concat_map(entries, ~f=entry =>
      written_pat_annotations(TupleEntry.value(entry))
    )
  | ListLit(ps) => List.concat_map(~f=written_pat_annotations, ps)
  | Cons(p1, p2)
  | Ap(p1, p2) => written_pat_annotations(p1) @ written_pat_annotations(p2)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | Wild
  | Atom(_)
  | LabelLit(_)
  | Constructor(_)
  | Var(_) => []
  };

let pat_binders = (p: Pat.t): binders =>
  List.fold(written_pat_annotations(p), ~init=no_binders, ~f=(acc, t) =>
    union_binders(acc, annotation_binders(t))
  );

/* What the implicit `typfun` for the binders [tp] of an expected `poly` calls
   them. One of those in [in_scope] has its written name, unless that is
   marked where it is written, as a base type's or one bound twice. Any other
   is called by a renaming, which no written name refers to
   (Ctx.lookup_in_term), and which nothing in [ctx] is called. */
let names_in_term =
    (~ctx: Ctx.t, ~in_scope: binders, tp: TPat.t): list(TyVar.t) => {
  let taken = (chosen, x) =>
    Option.is_some(Ctx.lookup_in_term(ctx, x))
    || Option.is_some(Ctx.lookup_tvar(ctx, x))
    || List.mem(chosen, x, ~equal=TyVar.equal);
  let written = x => TyVar.of_written(TyVar.written(x));
  let names = List.map(TPat.tyvars_of(tp), ~f=written);
  let name_of = (chosen, b, x) =>
    Id.Map.mem(in_scope, TPat.rep_id(b))
    && !Ctx.is_base_typ(written(x))
    && List.count(names, ~f=TyVar.equal(written(x))) == 1
      ? written(x) : TyVar.fresh(~taken=taken(chosen), x);
  List.fold(TPat.binders_of(tp), ~init=[], ~f=(chosen, b) =>
    switch (TPat.tyvar_of_utpat(b)) {
    | Some(x) => [name_of(chosen, b, x), ...chosen]
    | None => chosen
    }
  )
  |> List.rev;
};

/* What the implicit `typfun`s call the variables of [ana], if it is a `poly`, a
   `poly` of a `poly` and so on: of all those around one term. */
let rec all_names_in_term = (~ctx, ~in_scope, ~chain, ana): list(TyVar.t) =>
  switch (expected_typfun(~ctx, ~ana, ~chain)) {
  | Some((tp, body, chain)) =>
    let names = names_in_term(~ctx, ~in_scope, tp);
    let (ctx, _, body) = Typ.under_binder(ctx, tp, body);
    names @ all_names_in_term(~ctx, ~in_scope, ~chain, body);
  | None => []
  };

/* [own] comes first: what an item of a module binds itself is matched with
   the `poly` of its signature's line as a written `typfun` would be. */
let wrap_exp =
    (
      ~ctx: Ctx.t,
      ~ana: Typ.t,
      ~own: list(TyVar.t),
      ~in_scope: binders,
      ~chain: chain,
      e: Exp.t,
    )
    : option((Exp.t, chain)) =>
  switch (own) {
  | [_, ..._] =>
    Some((
      mk_typfun(~depth=chain.depth, own, e),
      {
        ...chain,
        depth: chain.depth + 1,
      },
    ))
  | [] =>
    /* Most expected types are no `poly`, which is less work to find than where
       a `typfun` would go. */
    switch (expected_typfun(~ctx, ~ana, ~chain)) {
    | Some((tp, _, extended)) =>
      let here =
        switch (place(~ctx, ~ana, e)) {
        | Around => true
        | Inside([]) => false
        | Inside([_, ..._] as others) =>
          let names = all_names_in_term(~ctx, ~in_scope, ~chain, ana);
          List.exists(others, ~f=mentions(names));
        };
      here
        ? Some((
            mk_typfun(
              ~depth=chain.depth,
              names_in_term(~ctx, ~in_scope, tp),
              e,
            ),
            extended,
          ))
        : None;
    | None => None
    }
  };

let quantifies_module = (~ctx: Ctx.t, ~ana: Typ.t, def: Exp.t): bool =>
  Option.is_some(
    wrap_exp(
      ~ctx,
      ~ana,
      ~own=[],
      ~in_scope=no_binders,
      ~chain=empty_chain,
      Exp.strip_wrappers(def),
    ),
  );

/* Looks through parentheses and projectors. */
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
  | Deferral
  | Label(_)
  | Rec(_)
  | ProofOf(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_) => None
  };

let rec under_implicit_polys = (ctx: Ctx.t, ty: Typ.t): (Ctx.t, Typ.t) => {
  let ty = MatchedTyp.head(ctx, ty);
  switch (split_implicit_poly(ty)) {
  | Some((tp, body)) =>
    let (ctx, _, body) = Typ.under_binder(ctx, tp, body);
    under_implicit_polys(ctx, body);
  | None => (ctx, ty)
  };
};

/* An implicit `poly` nested inside a type is kept, since hiding it would
   show a different type: `(a -> a, Int)` would read as
   `poly a -> (a -> a, Int)`. */
let strip_typ = (ty: Typ.t): Typ.t =>
  switch (split_implicit_poly(ty)) {
  | Some((_, body)) => body
  | None => ty
  };

let reads_the_same_without_poly =
    (ctx: Ctx.t, ~beside: list(Typ.t), ty: Typ.t): bool => {
  let names = tp => List.map(TPat.tyvars_of(tp), ~f=TyVar.written);
  switch (split_implicit_poly(ty)) {
  | None => true
  | Some((tp, body)) =>
    !ConstructorStaticsHelpers.is_poly(Typ.strip_wrappers(body))
    && List.for_all(names(tp), ~f=name =>
         Option.is_none(Ctx.lookup_in_term(ctx, TyVar.of_written(name)))
       )
    && List.for_all(beside, ~f=other =>
         switch (split_implicit_poly(other)) {
         | Some((other_tp, _)) =>
           List.equal(String.equal, names(tp), names(other_tp))
         | None => false
         }
       )
  };
};

let split_implicit_typfun = (e: Exp.t): option(Exp.t) =>
  switch (e.term) {
  | TypFun(tp, body, _) => is_implicit_tpat(tp) ? Some(body) : None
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
  | LabelLit(_)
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
  | ModuleExp(_) => None
  };

let rec strip_exp_f = (continue, e: Exp.t): Exp.t =>
  switch (e.term) {
  | TypFun(tp, body, _) when is_implicit_tpat(tp) =>
    Exp.map_term(~f_exp=strip_exp_f, ~f_typ=strip_typ_f, body)
  | TypAp(fn, _) when is_implicit_typap(e) =>
    let fn = Exp.map_term(~f_exp=strip_exp_f, ~f_typ=strip_typ_f, fn);
    {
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
  | LabelLit(_)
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
