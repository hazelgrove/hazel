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
  let rec go = (visits, bound, ty: Typ.t) =>
    TypWalk.visit(visits, ty, () =>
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
      | Projector(_, t) => go(visits, bound, t)
      | ProdProjection(t, _) =>
        if (!is_name(t)) {
          go(visits, bound, t);
        }
      | Arrow(t1, t2)
      | ProdExtension(t1, t2) =>
        go(visits, bound, t1);
        go(visits, bound, t2);
      | TypParamAp(f, arg) =>
        if (!is_name(f)) {
          go(visits, bound, f);
        };
        go(visits, bound, arg);
      | TypTuple(ts) => List.iter(~f=go(visits, bound), ts)
      | Prod(entries) =>
        List.iter(entries, ~f=entry =>
          go(visits, bound, TupleEntry.value(entry))
        )
      | Sum(variants) =>
        List.iter(
          ~f=
            fun
            | ConstructorMap.Variant(_, _, Some(t))
            | BadEntry(t) => go(visits, bound, t)
            | Variant(_, _, None) => (),
          variants,
        )
      | Poly(tp, t)
      | TypAbs(tp, t)
      | Rec(tp, t) =>
        let vars = TPat.tyvars_of(tp);
        let written = List.map(~f=TyVar.written, vars);
        let visits =
          TypWalk.under(
            vars @ List.map(~f=TyVar.of_written, written),
            visits,
          );
        go(visits, written @ bound, t);
      }
    );
  let visits = TypWalk.visits();
  List.iter(~f=go(visits, []), tys);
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

/* The variables of the outermost `poly` of an annotation, each by its name and
   its binder. `poly a -> poly b -> t` counts as one. No name in the definition
   means one that statics has renamed, as in the terms that the stepper shows,
   or one with the name of a base type, which is marked in the annotation. */
let rec outermost = (ty: Typ.t): list((TyVar.t, Id.t)) =>
  switch (Typ.strip_wrappers(ty).term) {
  | Poly(tp, body) =>
    List.filter_map(TPat.binders_of(tp), ~f=b =>
      TPat.tyvar_of_utpat(b)
      |> Option.filter(~f=x =>
           Option.is_some(TyVar.as_written(x)) && !Ctx.is_base_typ(x)
         )
      |> Option.map(~f=x => (x, TPat.rep_id(b)))
    )
    @ outermost(body)
  /* No other form is a `poly`. */
  | _ => []
  };

/* What a pattern annotates its definition with. The type that a signature's
   line gives an item is not written there (see [annotated]). */
let rec written_type = (p: Pat.t): Typ.t =>
  switch (p.term) {
  | Asc(inner, t) =>
    has_implicit_id(p.annotation.ids) ? written_type(inner) : t
  | Parens(p)
  | Projector(_, p) => written_type(p)
  | Tuple(entries) =>
    Prod(List.map(entries, ~f=TupleEntry.map(written_type))) |> Typ.temp
  /* These annotate at most a part of what is defined. */
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | Wild
  | Atom(_)
  | ListLit(_)
  | Constructor(_)
  | Cons(_)
  | Var(_)
  | LabelLit(_)
  | Ap(_) => Unknown(Internal) |> Typ.temp
  };

/* [def], annotated with [ty], in parts that each have variables of their own to
   name: the entries, if both are written as tuples, matched as statics does. */
let rec annotated_parts =
        (ty: Typ.t, def: Exp.t): list((Exp.t, list((TyVar.t, Id.t)))) =>
  switch (Typ.strip_wrappers(ty).term, Exp.strip_wrappers(def).term) {
  | (Prod(tys), Tuple(es)) when List.length(tys) <= List.length(es) =>
    /* Those too many, by their labels if they have any, come last. */
    let too_many = List.length(es) - List.length(tys);
    let nothing = Grammar.Unlabeled(Unknown(Internal) |> Typ.temp);
    let tys = tys @ List.init(too_many, ~f=_ => nothing);
    TupleEntry.(arrange(~place=Typ.label_claim, ~entry=term_claim, tys, es))
    |> List.map2_exn(tys, _, ~f=(ty, e) =>
         annotated_parts(TupleEntry.value(ty), TupleEntry.value(e))
       )
    |> List.concat;
  /* one definition */
  | _ => [(def, outermost(ty))]
  };

/* Type names, each with whether it stands before a dot, as `a` does in `a.t`. */
module Names =
  Stdlib.Set.Make({
    type t = (TyVar.t, bool);
    let compare = Poly.compare;
  });
let except = (names: Names.t, bound: list(TyVar.t)): Names.t =>
  Names.filter(((x, _)) => !List.mem(bound, x, ~equal=TyVar.equal), names);

/* The names in an expression, which depend on it alone: it is asked for them
   again for each definition that it is nested in, and for each curried `poly`
   around it. */
let names_in_parts: ObjectTable.t(Exp.t, Names.t) = ObjectTable.create();

/* The type names in [body] that neither [tp] nor anything in it binds. */
let rec names_under = (tp: TPat.t, body: Any.t): Names.t =>
  except(names_in(body), TPat.tyvars_of(tp))
/* `type tp = def`, with the names in what comes after it */
and names_from_type = (tp: TPat.t, def: Typ.t, after: Names.t): Names.t =>
  switch (TPat.head_of(tp)) {
  | Some((head, _, params)) =>
    List.fold(params, ~init=names_in(Typ(def)), ~f=(names, param) =>
      except(names, TPat.tyvars_of(param))
    )
    |> Names.union(after)
    |> except(_, [head])
  | None => Names.union(names_in(Typ(def)), after)
  }
/* [line], which binds [names] and annotates [def] with [ty], and [def], with the
   names in what comes after them. If one of [names] is `a`, `a.t` is there a type
   of that module, as a type variable has none. */
and names_from_def =
    (line: Any.t, names: list(string), ty: Typ.t, def: Exp.t, after: Names.t)
    : Names.t => {
  let is_module = ((x, before_dot)) =>
    before_dot && List.mem(names, TyVar.written(x), ~equal=String.equal);
  List.fold(
    annotated_parts(ty, def),
    ~init=Names.(union(names_in(line), filter(x => !is_module(x), after))),
    ~f=(names, (part, variables)) =>
    names_in(Exp(part))
    |> except(_, List.map(variables, ~f=fst))
    |> Names.union(names)
  );
}
and names_from_let = (p, def, after) =>
  names_from_def(Pat(p), Pat.bound_vars(p), written_type(p), def, after)
and names_from_module = (mp: MPat.t, def, after) => {
  let ty =
    switch (mp.term) {
    | Asc(_, t) => t
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | Var(_) => Unknown(Internal) |> Typ.temp
    };
  names_from_def(MPat(mp), MPat.names(mp), ty, def, after);
}
/* The type names in [part] that nothing in it binds, by rule 3. */
and names_in = (part: Any.t): Names.t =>
  switch (part) {
  | Exp(e) =>
    ObjectTable.find_or_add(names_in_parts, e, () => compute_names_in(part))
  /* Any other is as small as a line. */
  | _ => compute_names_in(part)
  }
and compute_names_in = (part: Any.t): Names.t => {
  let found = ref(Names.empty);
  let add = names => found := Names.union(found^, names);
  let f_exp = (continue, e: Exp.t) => {
    switch (e.term) {
    | TypFun(tp, body, _) => add(names_under(tp, Exp(body)))
    | TyAlias(tp, def, body) =>
      add(names_from_type(tp, def, names_in(Exp(body))))
    | Let(p, def, body) =>
      add(names_from_let(p, def, names_in(Exp(body))))
    | ModuleExp(mp, def, body) =>
      add(names_from_module(mp, def, names_in(Exp(body))))
    | Asc(def, t) => add(names_from_def(Typ(t), [], t, def, Names.empty))
    | Module(items) =>
      List.fold_right(items, ~init=Names.empty, ~f=(item: Mod.t, after) =>
        switch (item.term) {
        | ModType(tp, def) => names_from_type(tp, def, after)
        | ModLet(p, def) => names_from_let(p, def, after)
        | ModuleMod(mp, def) => names_from_module(mp, def, after)
        /* These bind no type name and are not annotated. */
        | Invalid(_)
        | EmptyHole
        | MultiHole(_)
        | ModExp(_) => Names.union(names_in(Mod(item)), after)
        }
      )
      |> add
    /* These bind no type name and annotate no definition. */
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
    | Projector(_) => ignore(continue(e): Exp.t)
    };
    e;
  };
  let f_typ = (continue, t: Typ.t) => {
    switch (t.term) {
    | Var(x) => add(Names.singleton((x, false)))
    | ProdProjection({ term: Var(x), _ }, _) =>
      add(Names.singleton((x, true)))
    | Poly(tp, body)
    | TypAbs(tp, body)
    | Rec(tp, body) => add(names_under(tp, Typ(body)))
    | Sig(items) =>
      List.fold_right(items, ~init=Names.empty, ~f=(item: Sig.t, after) =>
        switch (item.term) {
        | SigType(tp, def) => names_from_type(tp, def, after)
        /* These bind no type name. */
        | Invalid(_)
        | EmptyHole
        | MultiHole(_)
        | SigLet(_) => Names.union(names_in(Sig(item)), after)
        }
      )
      |> add
    /* These bind no type name. */
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | List(_)
    | Arrow(_)
    | TypParamAp(_)
    | TypTuple(_)
    | Deferral
    | Sum(_)
    | Prod(_)
    | Label(_)
    | Parens(_)
    | Projector(_)
    | ProofOf(_)
    | ProdProjection(_)
    | ProdExtension(_) => ignore(continue(t): Typ.t)
    };
    t;
  };
  ignore(Any.map_term(~f_exp, ~f_typ, part): Any.t);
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
  | TyAlias(tp, def, _) =>
    Inside([Exp(Exp.fresh(TyAlias(tp, def, Exp.fresh(EmptyHole))))])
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

let example_instantiation =
    (ctx: Ctx.t, e: Exp.t, ~ana: Typ.t, ~syn: Typ.t): option(string) => {
  let is_type_var = (name: string): bool =>
    Option.exists(Ctx.lookup_in_term(ctx, TyVar.of_written(name)), ~f=meant =>
      Ctx.is_abstract(ctx, meant)
      && Option.equal(
           TypKind.equal,
           Ctx.lookup_tvar_typ_kind(ctx, meant),
           Some(TypKind.Type),
         )
    );
  let example_for = (name: TyVar.t): string => {
    let written = TyVar.written(name);
    switch (
      Option.bind(
        Ctx.lookup_in_term(ctx, TyVar.of_written(written)),
        ~f=Ctx.lookup_tvar(ctx),
      )
    ) {
    | Some(Abstract) when is_type_var(written) => written
    | Some(Called(called)) when is_type_var(called) => called
    | Some(Abstract | Called(_) | Singleton(_))
    | None => "Int"
    };
  };
  let rec arguments = (syn: Typ.t): option(string) =>
    switch (Typ.weak_head_normalize(ctx, syn).term) {
    | Poly(tp, _) when TPat.binds_any_number(tp) => None
    | Poly(tp, body) =>
      let binders = TPat.binders_of(tp);
      let unknown = List.map(binders, ~f=_ => Typ.temp(Unknown(Internal)));
      let examples =
        List.map(binders, ~f=binder =>
          switch (TPat.tyvars_of(binder)) {
          | [name] => example_for(name)
          /* A binder has one name, or none where it is a hole. */
          | _ => "Int"
          }
        );
      let body = Typ.subst_many(unknown, binders, body);
      let here = "@<" ++ String.concat(~sep=", ", examples) ++ ">";
      Typ.is_consistent(ctx, body, ana)
        ? Some(here) : Option.map(arguments(body), ~f=rest => here ++ rest);
    /* Only a `poly` takes type arguments. */
    | _ => None
    };
  let rec path = (e: Exp.t): option(string) =>
    switch (e.term) {
    | Var(name)
    /* A module's name, too, is read as a constructor. */
    | Constructor(name, _) => Some(name)
    | Dot(e, { term: Label(label), _ }) =>
      Option.map(path(e), ~f=e =>
        e ++ "." ++ Token.quote_label_when_necessary(label)
      )
    /* Too long to repeat. */
    | _ => None
    };
  let name = Option.value(path(e), ~default="e");
  switch (Typ.weak_head_normalize(ctx, ana).term) {
  | Poly(_) => None
  /* Any other type is one that an instance can have. */
  | _ => Option.map(arguments(syn), ~f=arguments => name ++ arguments)
  };
};

/* What the annotation of the innermost definition around a place lets it name:
   [here], where the annotation stands in [outside]. [parts]: the same for each
   part of the definition, by its id, until one is entered. */
type scope = {
  outside: Ctx.t,
  here: list((TyVar.t, Id.t)),
  parts: list((Id.t, list((TyVar.t, Id.t)))),
};
let empty_scope: scope = {
  outside: Ctx.empty,
  here: [],
  parts: [],
};

let annotate = (outside: Ctx.t, ty: Typ.t, def: Exp.t): scope => {
  outside,
  here: [],
  parts:
    List.map(annotated_parts(ty, def), ~f=((part, variables)) =>
      (Exp.rep_id(part), variables)
    ),
};

let enter = (scope: scope, e: Exp.t): scope =>
  switch (List.Assoc.find(scope.parts, Exp.rep_id(e), ~equal=Id.equal)) {
  | Some(here) => {
      ...scope,
      here,
      parts: [],
    }
  | None => scope
  };

let is_here = (scope: scope, b: TPat.t): bool =>
  List.exists(scope.here, ~f=((_, id)) => Id.equal(id, TPat.rep_id(b)));

/* Whether [x] means a variable of the annotation in ctx: nothing written binds it
   further in, and the variable's `typfun` is not around already. */
let means_here = (ctx: Ctx.t, scope: scope, x: TyVar.t): bool =>
  Option.equal(
    TyVar.equal,
    Ctx.lookup_in_term(ctx, x),
    Ctx.lookup_in_term(scope.outside, x),
  );

/* The name of the annotation's variable with the binder [b], if it can be named
   in ctx. Of two with one name, that is the inner. */
let name_here = (ctx: Ctx.t, scope: scope, b: TPat.t): option(TyVar.t) => {
  let is_b = ((_, id)) => Id.equal(id, TPat.rep_id(b));
  List.find(scope.here, ~f=is_b)
  |> Option.map(~f=fst)
  |> Option.filter(~f=x =>
       means_here(ctx, scope, x)
       && List.find(List.rev(scope.here), ~f=((y, _)) =>
            TyVar.equal(x, y)
          )
       |> Option.exists(~f=is_b)
     );
};

let is_left_out = (ctx: Ctx.t, name: string): bool =>
  List.exists(
    ctx.entries,
    ~f=
      fun
      | TVarEntry({ in_term, id, _ }) =>
        Id.is_implicit(id)
        && Option.is_none(TyVar.as_written(in_term))
        && String.equal(TyVar.written(in_term), name)
      | VarEntry(_)
      | ConstructorEntry(_)
      | LivelitEntry(_) => false,
  );

/* What the implicit `typfun` for the binders [tp] of an expected `poly` calls
   them: a variable that can be named by its name, and any other by a renaming,
   which no written name refers to (Ctx.lookup_in_term), and which nothing in
   [ctx] is called. */
let names_in_term = (~ctx: Ctx.t, ~scope: scope, tp: TPat.t): list(TyVar.t) => {
  let taken = (chosen, x) =>
    Option.is_some(Ctx.lookup_in_term(ctx, x))
    || Option.is_some(Ctx.lookup_tvar(ctx, x))
    || List.mem(chosen, x, ~equal=TyVar.equal);
  List.fold(TPat.binders_of(tp), ~init=[], ~f=(chosen, b) =>
    switch (TPat.tyvar_of_utpat(b)) {
    | Some(x) => [
        name_here(ctx, scope, b)
        |> Option.value_or_thunk(~default=() =>
             TyVar.fresh(~taken=taken(chosen), x)
           ),
        ...chosen,
      ]
    | None => chosen
    }
  )
  |> List.rev;
};

let call_otherwise =
    (ctx: Ctx.t, scope: scope, ~expected: TPat.t, written: TPat.t): Ctx.t =>
  List.foldi(
    TPat.binders_of(expected),
    ~init=ctx,
    ~f=(i, ctx, b) => {
      let called =
        List.nth(TPat.binders_of(written), i)
        |> Option.bind(~f=TPat.tyvar_of_utpat);
      switch (name_here(ctx, scope, b)) {
      | Some(name) when !Option.equal(TyVar.equal, Some(name), called) =>
        let taken = x => Option.is_some(Ctx.lookup_tvar(ctx, x));
        Ctx.extend_tvar(
          ctx,
          {
            name: TyVar.fresh(~taken, name),
            in_term: name,
            id: TPat.rep_id(written),
            kind:
              switch (called) {
              | Some(x) when !Ctx.is_base_typ(x) => Called(TyVar.written(x))
              /* not called anything yet */
              | Some(_)
              | None => Singleton(Unknown(Internal) |> Typ.temp)
              },
            typ_kind: Unknown,
          },
        );
      | Some(_)
      | None => ctx
      };
    },
  );

/* [own] comes first: what an item of a module binds itself is matched with
   the `poly` of its signature's line as a written `typfun` would be. */
let wrap_exp =
    (
      ~ctx: Ctx.t,
      ~ana: Typ.t,
      ~own: list(TyVar.t),
      ~scope: scope,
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
          /* Those of all `poly`s of the annotation: the `typfun` of one that is
             further in would be there too. */
          let names =
            List.exists(TPat.binders_of(tp), ~f=is_here(scope))
              ? List.map(scope.here, ~f=fst)
                |> List.filter(~f=means_here(ctx, scope))
              : [];
          !List.is_empty(names)
          && List.exists(
               others,
               ~f=other => {
                 let is_used = ((x, _)) =>
                   List.mem(names, x, ~equal=TyVar.equal);
                 Names.exists(is_used, names_in(other));
               },
             );
        };
      here
        ? Some((
            mk_typfun(
              ~depth=chain.depth,
              names_in_term(~ctx, ~scope, tp),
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
      ~scope=empty_scope,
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
    let tp_names = names(tp);
    /* Reading [body] without `poly tp ->` must quantify the same names in the
       same order: expanding a parameterized alias can drop or reorder them. */
    let requantifies_same = () => {
      let ctx_without_tp: Ctx.t = {
        ...ctx,
        entries:
          List.filter(
            ctx.entries,
            ~f=
              fun
              | TVarEntry({ in_term, _ }) =>
                !
                  List.mem(
                    tp_names,
                    TyVar.written(in_term),
                    ~equal=String.equal,
                  )
              | VarEntry(_)
              | ConstructorEntry(_)
              | LivelitEntry(_) => true,
          ),
      };
      let renamed_binders =
        List.filter_map(TPat.binders_of(tp), ~f=b =>
          TPat.tyvar_of_utpat(b)
          |> Option.filter(~f=x => Option.is_none(TyVar.as_written(x)))
          |> Option.map(~f=x =>
               (b, Typ.temp(Var(TyVar.of_written(TyVar.written(x)))))
             )
        );
      let body =
        switch (renamed_binders) {
        | [] => body
        | [_, ..._] =>
          let (binders, written) = List.unzip(renamed_binders);
          Typ.subst_many(written, binders, body);
        };
      List.equal(
        String.equal,
        free_tvars(~ctx=ctx_without_tp, [body]),
        tp_names,
      );
    };
    !ConstructorStaticsHelpers.is_poly(Typ.strip_wrappers(body))
    && List.for_all(TPat.binders_of(tp), ~f=b =>
         TPat.tyvar_of_utpat(b)
         |> Option.bind(~f=x =>
              Ctx.lookup_in_term(ctx, TyVar.of_written(TyVar.written(x)))
            )
         |> Option.for_all(~f=meant
              /* the `typfun` that has this type, around its own body */
              =>
                Option.equal(
                  Id.equal,
                  Ctx.lookup_tvar_id(ctx, meant),
                  Some(TPat.rep_id(b)),
                )
              )
       )
    && requantifies_same()
    && List.for_all(beside, ~f=other =>
         switch (split_implicit_poly(other)) {
         | Some((other_tp, _)) =>
           List.equal(String.equal, tp_names, names(other_tp))
         | None => false
         }
       );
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
  /* What is bound to `f` is called `f` on the outermost abstraction only. */
  | TypFun(tp, body, name) when is_implicit_tpat(tp) =>
    let body = Exp.map_term(~f_exp=strip_exp_f, ~f_typ=strip_typ_f, body);
    Exp.map_fn_name(written => Option.first_some(written, name), body);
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
