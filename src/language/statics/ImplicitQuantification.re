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

/* Whether a name, written where [ctx] is in scope, is a type variable that
   nothing binds. */
let is_free = (ctx: Ctx.t, name: string): bool =>
  quantifiable(name)
  && Option.is_none(Ctx.lookup_in_term(ctx, TyVar.of_written(name)));

/* The type variables that [tys] quantify where [ctx] is in scope, in order of
   first occurrence, each with the place of that one. Each `let` line of a
   signature quantifies its own (resolve_written), and a name that nothing binds
   in one of its `type` members is an error there. */
let free_tvars =
    (~ctx: Ctx.t, tys: list(Typ.t)): list((string, option(Id.t))) =>
  List.concat_map(tys, ~f=TypWalk.first_uses)
  |> List.filter_map(~f=((x, use)) =>
       TyVar.as_written(x)
       |> Option.filter(~f=is_free(ctx))
       |> Option.map(~f=name => (name, IdTagged.place(use)))
     )
  |> ListUtil.dedup_f(((x, _), (y, _)) => String.equal(x, y));

type variable = (TyVar.t, option(Id.t));

/* A binder list for [variables], with implicit ids derived from [seed]: a
   single `Var` or a `Tuple` of them, as a written `poly a, b` parses. */
let mk_tpat = (~seed: Id.t, variables: list(variable)): TPat.t => {
  let var = ((name, place)) =>
    IdTagged.mk_internal(
      [
        Id.derive_implicit(~salt="implicit-tvar-" ++ TyVar.show(name), seed),
        ...Option.to_list(place),
      ],
      Var(name): TPat.term,
    );
  switch (variables) {
  | [variable] => var(variable)
  | []
  | [_, _, ..._] =>
    IdTagged.mk_internal(
      [Id.derive_implicit(~salt="implicit-tpat", seed)],
      Tuple(List.map(~f=var, variables)): TPat.term,
    )
  };
};

/* What a binding's pattern says of the value that it names. */
type annotated =
  | By(Typ.t)
  | Not
  /* It takes the value apart, which a value of a `poly` type can't be; or it
     names a module. */
  | Never;

/* `x`, `_`, or either annotated, looking through parentheses and projectors:
   `let (x : t) = e` is read as `let x : t = e`. The type that the line of a
   signature gives an item of a module is put on it with an implicit id
   (ModuleHelpers.modlet_pat), and is no annotation of the item. */
let rec annotated = (p: Pat.t): annotated =>
  switch (p.term) {
  | Var(_)
  | Wild => MPat.names_module(p) ? Never : Not
  | Parens(p)
  | Projector(_, p) => annotated(p)
  | Asc(inner, t) =>
    switch (annotated(inner)) {
    | Not => has_implicit_id(p.annotation.ids) ? Not : By(t)
    | By(_)
    | Never => Never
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
  | Ap(_) => Never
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
  | Annotation(list(variable))
  | Definition(list(variable));

let bound_here = (~ctx: Ctx.t, ~def: option(Exp.t), p: Pat.t): quantified => {
  let free = tys =>
    free_tvars(~ctx, tys)
    |> List.map(~f=((name, place)) => (TyVar.of_written(name), place));
  switch (annotated(p)) {
  | By(t) =>
    switch (free([t])) {
    | [] => Nothing
    | [_, ..._] as variables => Annotation(variables)
    }
  | Not =>
    switch (Option.bind(def, ~f=fun_of)) {
    | Some((p, body)) =>
      switch (free(fun_signature(p, body))) {
      | [] => Nothing
      | [_, ..._] as variables => Definition(variables)
      }
    | None => Nothing
    }
  | Never => Nothing
  };
};

/* [p] with its annotation quantified over [variables]. */
let rec quantify_annotation = (variables: list(variable), p: Pat.t): Pat.t =>
  switch (p.term) {
  | Asc(inner, t) =>
    let seed = Typ.rep_id(t);
    let poly: Typ.t =
      IdTagged.mk_internal(
        [Id.derive_implicit(~salt="implicit-poly", seed)],
        Poly(mk_tpat(~seed, variables), t): Typ.term,
      );
    {
      ...p,
      term: Asc(inner, poly),
    };
  | Parens(q) => {
      ...p,
      term: Parens(quantify_annotation(variables, q)),
    }
  | Projector(pr, q) => {
      ...p,
      term: Projector(pr, quantify_annotation(variables, q)),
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

let quantify_pat = (~ctx: Ctx.t, ~def=?, p: Pat.t): (Pat.t, list(variable)) =>
  switch (bound_here(~ctx, ~def, p)) {
  | Nothing => (p, [])
  | Annotation(variables) => (quantify_annotation(variables, p), [])
  | Definition(variables) => (p, variables)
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
  switch (ty, Ctx.lookup_value(ctx, ctr)) {
  | (None, Some(Variable(_))) => true
  | (None, Some(Constructor(_)) | None)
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
  let { name, typ, _ }: MPat.parts = MPat.parts(mp);
  let ty = Option.value(typ, ~default=Unknown(Internal) |> Typ.temp);
  names_from_def(MPat(mp), Option.to_list(name), ty, def, after);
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
        | SigLet(_)
        | SigModule(_) => Names.union(names_in(Sig(item)), after)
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
let mk_typfun = (~depth: int, variables: list(variable), e: Exp.t): Exp.t => {
  let seed =
    Id.derive(
      ~salt="implicit-depth-" ++ string_of_int(depth),
      Exp.rep_id(e),
    );
  IdTagged.mk_internal(
    [Id.derive_implicit(~salt="implicit-typfun", seed)],
    TypFun(mk_tpat(~seed, variables), e, None): Exp.term,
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
    let binder = recursive_binder(ctx, ana);
    let unfolds_again =
      Option.exists(binder, ~f=List.mem(chain.unfolded, ~equal=Id.equal));
    Typ.puts_under_typfun(tp, body) && !unfolds_again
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

/* How to write [e], a polymorphic value of type [syn], where [ana] is expected
   and [e] alone does not fit: `id@<Int>` for `id` in `id(1)`. Which types to
   write only the user knows, so Int stands for each, but a variable that has
   its name in scope for itself, as a recursive call needs it. None if no type
   arguments can make it fit, or if another `poly` is expected. A recursive type
   is unfolded for each, but not again within itself: `type R = poly a -> R`
   takes type arguments without end. */
type instantiation = {
  /* None for an expression that is no name. */
  name: option(string),
  arguments: int,
  example: string,
};
let example_instantiation =
    (ctx: Ctx.t, e: Exp.t, ~ana: Typ.t, ~syn: Typ.t): option(instantiation) => {
  /* What the user can write for [name] there: a type variable of that name, or
     what a `typfun` calls it. */
  let rec example_for = (name: string): string =>
    switch (
      Ctx.lookup_in_term(ctx, TyVar.of_written(name))
      |> Option.bind(~f=Ctx.lookup_tvar_entry(ctx))
    ) {
    | Some({ kind: Abstract, typ_kind: Type, _ }) => name
    | Some({ kind: Called(called), _ }) => example_for(called)
    /* a type function, or an alias or a module of that name */
    | Some({ kind: Abstract | Singleton(_), _ })
    | None => "Int"
    };
  let rec arguments =
          (~unfolded: list(Id.t)=[], syn: Typ.t): option((int, string)) => {
    let recursive = Option.to_list(recursive_binder(ctx, syn));
    let unfolds_again =
      List.exists(recursive, ~f=List.mem(unfolded, ~equal=Id.equal));
    switch (MatchedTyp.head(ctx, syn).term) {
    | Poly(_) when unfolds_again => None
    | Poly(tp, _) when TPat.binds_any_number(tp) => None
    | Poly(tp, body) =>
      let binders = TPat.binders_of(tp);
      let unknown = List.map(binders, ~f=_ => Typ.temp(Unknown(Internal)));
      let examples =
        List.map(binders, ~f=binder =>
          switch (TPat.tyvars_of(binder)) {
          | [name] => example_for(TyVar.written(name))
          /* A binder has one name, or none where it is a hole. */
          | _ => "Int"
          }
        );
      let body = Typ.subst_many(unknown, binders, body);
      let here = "@<" ++ String.concat(~sep=", ", examples) ++ ">";
      let count = List.length(binders);
      Typ.is_consistent(ctx, body, ana)
        ? Some((count, here))
        : Option.map(
            arguments(~unfolded=recursive @ unfolded, body),
            ~f=((more, rest)) =>
            (count + more, here ++ rest)
          );
    /* Only a `poly` takes type arguments. */
    | _ => None
    };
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
    | Parens(e)
    | Projector(_, e) => path(e)
    /* No name, and can be too long to repeat. */
    | Dot(_)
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
    | LivelitName(_)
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
  switch (MatchedTyp.head(ctx, ana).term) {
  | Poly(_) => None
  /* Any other type is one that an instance can have. */
  | _ =>
    Option.map(
      arguments(syn),
      ~f=((arguments, text)) => {
        let name = path(e);
        {
          name,
          arguments,
          example: Option.value(name, ~default="e") ++ text,
        };
      },
    )
  };
};

let type_arguments_message =
    (ctx: Ctx.t, e: Exp.t, ~with_subject: bool, ~ana: Typ.t, ~syn: Typ.t)
    : option(list(Message.part)) =>
  example_instantiation(ctx, e, ~ana, ~syn)
  |> Option.map(~f=({ name, arguments, example }) =>
       (
         with_subject
           ? Message.[
               switch (name) {
               | Some(name) => Code(name)
               | None => Text("This")
               },
               Text(" has type "),
             ]
           : []
       )
       @ Message.[
           Typ(syn),
           Text(
             (with_subject ? "; it needs " : "; needs ")
             ++ (arguments == 1 ? "a type argument" : "type arguments")
             ++ ", e.g. ",
           ),
           Code(example),
         ]
     );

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

/* The variables of the implicit `typfun` for the binders [tp] of an expected
   `poly`, each with the place of the binder. One that can be named has its name,
   and any other a renaming, which no written name refers to
   (Ctx.lookup_in_term), and which nothing in [ctx] is called. */
let variables_in_term =
    (~ctx: Ctx.t, ~scope: scope, tp: TPat.t): list(variable) => {
  let taken = (chosen, x) =>
    Option.is_some(Ctx.lookup_in_term(ctx, x))
    || Option.is_some(Ctx.lookup_tvar(ctx, x))
    || List.exists(chosen, ~f=((y, _)) => TyVar.equal(x, y));
  List.fold(TPat.binders_of(tp), ~init=[], ~f=(chosen, b) =>
    switch (TPat.tyvar_of_utpat(b)) {
    | Some(x) => [
        (
          name_here(ctx, scope, b)
          |> Option.value_or_thunk(~default=() =>
               TyVar.fresh(~taken=taken(chosen), x)
             ),
          TPat.place_of_name(b),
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
            written_at: TPat.place_of_name(b),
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
      ~own: list(variable),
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
              variables_in_term(~ctx, ~scope, tp),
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

let leave_out_poly =
    (~of_constructor=false, ctx: Ctx.t, ty: Typ.t)
    : option((list(TyVar.t), Typ.t)) => {
  let ty = Typ.as_displayed(ty);
  let split =
    switch (Typ.term_of(ty)) {
    | Poly(tp, body) when of_constructor => Some((tp, body))
    /* All others have only an inserted one to leave out. */
    | _ => split_implicit_poly(ty)
    };
  Option.map(
    split,
    ~f=((tp, body)) => {
      let (_, tp, body) = Typ.under_binder(ctx, tp, body);
      (TPat.tyvars_of(tp), body);
    },
  );
};

let shown_type = (~of_constructor=?, ctx: Ctx.t, ty: Typ.t): Typ.t =>
  leave_out_poly(~of_constructor?, ctx, ty)
  |> Option.value_map(~default=ty, ~f=snd);

let read_as =
    (ctx: Ctx.t, ~left_out: list(TyVar.t), body: Typ.t)
    : (list(TyVar.t), Typ.t) => {
  let found =
    List.filter(Typ.free_vars(~types_only=true, body), ~f=x =>
      List.mem(left_out, x, ~equal=TyVar.equal)
      || Option.is_none(Ctx.lookup_tvar(ctx, x))
      && is_free(ctx, TyVar.written(x))
    );
  let ty =
    switch (List.map(found, ~f=x => TPat.temp(Var(x)))) {
    | [] => body
    | [tp] => Poly(tp, body) |> Typ.temp
    | [_, _, ..._] as tps => Poly(Tuple(tps) |> TPat.temp, body) |> Typ.temp
    };
  (found, ty);
};

/* A type as it is shown, for the types that read the same: [reading], what the
   reader takes it for, and [whole], what it is. */
type reading = {
  left_out: list(TyVar.t),
  /* The variables that the reader finds, and then those left out that the text
     does not have. */
  names: list(TyVar.t),
  body: Typ.t,
  reading: Typ.t,
  whole: Typ.t,
};

let reading_of = (ctx: Ctx.t, ty: Typ.t): reading => {
  let (left_out, body) =
    Option.value(leave_out_poly(ctx, ty), ~default=([], ty));
  let (found, reading) = read_as(ctx, ~left_out, body);
  {
    left_out,
    names:
      found
      @ List.filter(left_out, ~f=x => !List.mem(found, x, ~equal=TyVar.equal)),
    body,
    reading: Typ.normalize(ctx, reading),
    whole: Typ.normalize(ctx, Typ.as_displayed(ty)),
  };
};

/* Two of these types that do not fit each other though what they read as does.
   Each is compared with the meet of those that read alike. */
let look_the_same =
    (ctx: Ctx.t, readings: list(reading)): option((reading, reading)) => {
  let meet = Typ.meet(ctx);
  let rec put = (r, groups) =>
    switch (groups) {
    | [] => Ok([(r.reading, r.whole, [r])])
    | [(reading, whole, alike) as group, ...groups] =>
      switch (meet(reading, r.reading), meet(whole, r.whole)) {
      | (None, _) => Result.map(put(r, groups), ~f=List.cons(group))
      | (Some(reading), Some(whole)) =>
        Ok([(reading, whole, [r, ...alike]), ...groups])
      | (Some(_), None) =>
        switch (
          List.find(List.rev(alike), ~f=s =>
            Option.is_none(meet(s.whole, r.whole))
          )
        ) {
        | Some(s) => Error((s, r))
        | None => Ok([group, ...groups])
        }
      }
    };
  List.fold_result(readings, ~init=[], ~f=(groups, r) => put(r, groups))
  |> Result.error;
};

/* How many type arguments a type takes, by each of its outermost `poly`s. */
let rec arguments_of = (ty: Typ.t): list(int) => {
  let ty = Typ.strip_wrappers(ty);
  switch (Typ.term_of(ty)) {
  | Poly(tp, body) => [
      List.length(TPat.binders_of(tp)),
      ...arguments_of(body),
    ]
  /* No other form takes any. */
  | _ => []
  };
};

/* What `poly`s that are not shown leave unsaid of these types. */
let left_out_message =
    (ctx: Ctx.t, ~ana: option(Typ.t)=?, tys: list(Typ.t))
    : option(list(Message.part)) => {
  let all = Option.to_list(ana) @ tys;
  let is_implicit = ty =>
    Option.is_some(split_implicit_poly(Typ.as_displayed(ty)));
  let readings =
    List.exists(all, ~f=is_implicit)
      ? List.map(all, ~f=reading_of(ctx)) : [];
  look_the_same(ctx, readings)
  |> Option.map(~f=((first, second)) => {
       let total = r =>
         List.sum((module Int), arguments_of(r.whole), ~f=Fn.id);
       /* `poly a, b` takes as many as `poly a -> poly b`, but two at once. */
       let at_once = r =>
         List.hd(arguments_of(r.whole)) |> Option.value(~default=0);
       let number = total(first) == total(second) ? at_once : total;
       if (number(first) != number(second)) {
         let numbers = List.map(readings, ~f=number);
         switch (ana, numbers) {
         | (Some(_), [expected, got]) => [
             Message.Text(
               Printf.sprintf(
                 "expecting %d type argument%s, got %d",
                 expected,
                 expected == 1 ? "" : "s",
                 got,
               ),
             ),
           ]
         | (Some(_) | None, _) => [
             Message.Text(
               Printf.sprintf(
                 "they take %s and %d type arguments",
                 String.concat(
                   ~sep=", ",
                   List.map(List.drop_last_exn(numbers), ~f=Int.to_string),
                 ),
                 List.last_exn(numbers),
               ),
             ),
           ]
         };
       } else {
         /* Both orders in the names of one of the two, which the variables of the
            other have the places of. A written `poly` has its own order. */
         let named =
           List.length(second.names) > List.length(first.names)
             ? second : first;
         /* As the type shows them, or alone, one that it does not have. */
         let names = {
           let alone = List.map(named.names, ~f=x => Typ.temp(Var(x)));
           let show =
             Typ.show_vars_in(
               ~ctx,
               List.map(readings, ~f=r => r.body) @ alone,
             );
           let shown = ty => Id.Map.data(snd(show(ty)));
           let in_body = shown(named.body);
           List.map2_exn(named.names, alone, ~f=(x, ty) =>
             List.find_map(
               in_body @ shown(ty),
               ~f=({ var, written, tag, _ }: Typ.shown_var) =>
               Option.some_if(
                 TyVar.equal(var, x),
                 written ++ Option.value(tag, ~default=""),
               )
             )
             |> Option.value(~default=TyVar.written(x))
           );
         };
         let order = r => {
           let places =
             switch (r.left_out) {
             | [] => List.init(at_once(r), ~f=Fn.id)
             | left_out =>
               List.filter_map(left_out, ~f=x =>
                 List.findi(r.names, ~f=(_, y) => TyVar.equal(x, y))
                 |> Option.map(~f=fst)
               )
             };
           Message.Code(
             "<"
             ++ String.concat(
                  ~sep=", ",
                  List.filter_map(places, ~f=List.nth(names)),
                )
             ++ ">",
           );
         };
         let (before, between) =
           Option.is_some(ana)
             ? ("expecting the type arguments in the order ", ", got ")
             : ("they take the type arguments in different orders, ", " and ");
         [
           Message.Text(before),
           order(first),
           Text(between),
           order(second),
         ];
       };
     });
};

let unsaid_message = (ctx: Ctx.t, ~polys_shown=false, ~ana=?, tys) =>
  Option.first_some(
    LabeledTupleStaticsHelpers.hidden_label_message(ctx, ~ana?, tys),
    polys_shown ? None : left_out_message(ctx, ~ana?, tys),
  );

/* Of an implicit `poly` with the binders [tp]. */
let reads_the_same_without_poly = (ctx: Ctx.t, tp: TPat.t, body: Typ.t): bool =>
  !ConstructorStaticsHelpers.is_poly(Typ.strip_wrappers(body))
  /* Read without the `poly`, the names that nothing binds are quantified. */
  && List.equal(
       TyVar.equal,
       List.filter(Typ.free_vars(~types_only=true, body), ~f=x =>
         is_free(ctx, TyVar.written(x))
       ),
       TPat.tyvars_of(tp),
     );

let to_read_back = (ctx: Ctx.t, ty: Typ.t): Typ.t => {
  /* What a type is displayed as decides what is outermost in it. */
  let ty = Typ.as_displayed(ty);
  switch (split_implicit_poly(ty)) {
  | Some((tp, body)) when reads_the_same_without_poly(ctx, tp, body) => body
  | Some(_)
  | None => ty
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
