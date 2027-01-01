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
  | TypeParams(p, _) => pat_annotations(p)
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
  | Qualified(_)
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
       |> Option.map(~f=name =>
            (name, IdTagged.place(Grammar.written(use)))
          )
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
  /* A module function quantifies its header, but an annotation on the
     module name itself cannot turn a module into a type function. */
  | ModuleName
  /* It takes the value apart, which a value of a `poly` type can't be. */
  | Never;

/* `x`, `_`, or either annotated, looking through parentheses and projectors:
   `let (x : t) = e` is read as `let x : t = e`. The type that the line of a
   signature gives an item of a module is what the item is checked against
   (ModuleHelpers.expected_pat_type), and no annotation of it. */
let rec annotated = (p: Pat.t): annotated =>
  switch (p.term) {
  | Var(_)
  | Wild => MPat.names_module(p) ? ModuleName : Not
  | Parens(p)
  | Projector(_, p) => annotated(p)
  | Asc(inner, t) =>
    switch (annotated(inner)) {
    | Not => By(t)
    | ModuleName
    | By(_)
    | Never => Never
    }
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | Atom(_)
  | ListLit(_)
  | Qualified(_)
  | Constructor(_)
  | Cons(_)
  | Tuple(_)
  | LabelLit(_)
  | TypeParams(_)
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
  | ModuleName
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
      Grammar.typ(
        IdTagged.mk_internal(
          [Id.derive_implicit(~salt="implicit-poly", seed)],
          Poly(mk_tpat(~seed, variables), t): Typ.term,
        ),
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
  | Qualified(_)
  | Constructor(_)
  | Cons(_)
  | Var(_)
  | Tuple(_)
  | LabelLit(_)
  | TypeParams(_)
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

/* Each outermost `poly` takes its own group of arguments. Only named slots
   enter scope, but a pattern edit must also account for unnamed arguments.
   No name in the definition
   means one that statics has renamed, as in the terms that the stepper shows,
   or one with the name of a base type, which is marked in the annotation. */
let rec outermost = (~site, ty: Typ.t) =>
  switch (Typ.written_term(Typ.strip_wrappers(ty))) {
  | Poly(tp, body) =>
    let group =
      List.map(TPat.binders_of(tp), ~f=b =>
        TPat.tyvar_of_utpat(b)
        |> Option.filter(~f=x =>
             Option.is_some(TyVar.as_written(x)) && !Ctx.is_base_typ(x)
           )
        |> Option.map(~f=x => (x, site(b)))
      );
    [group, ...outermost(~site, body)];
  /* No other form is a `poly`. */
  | _ => []
  };

/* A pattern edit pairs the written parameters before seeing which
   parts of the definition need an implicit type function. */
let rec annotation_groups = (ty: Typ.t): list(list(option(variable))) =>
  switch (Typ.written_term(Typ.strip_wrappers(ty))) {
  | Prod(entries) =>
    List.concat_map(entries, ~f=entry =>
      annotation_groups(TupleEntry.value(entry))
    )
  /* Each entry has its own outermost quantifiers. */
  | _ => outermost(~site=TPat.place_of_name, ty)
  };

/* What a pattern annotates its definition with. */
let rec written_type = (p: Pat.t): Typ.t =>
  switch (p.term) {
  | Asc(_, t) => t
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
  | Qualified(_)
  | Constructor(_)
  | Cons(_)
  | Var(_)
  | LabelLit(_)
  | TypeParams(_)
  | Ap(_) => Unknown(Internal) |> Typ.temp
  };

/* [def], annotated with [ty], in parts that each have variables of their own to
   name: the entries, if both are written as tuples, matched as statics does. */
let rec annotated_parts =
        (ty: Typ.t, def: Exp.t): list((Exp.t, list((TyVar.t, Id.t)))) =>
  switch (
    Typ.written_term(Typ.strip_wrappers(ty)),
    Exp.strip_wrappers(def).term,
  ) {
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
  | _ => [
      (
        def,
        List.concat_map(
          outermost(~site=TPat.rep_id, ty),
          ~f=List.filter_opt,
        ),
      ),
    ]
  };

/* A module root never uses an implicit type variable. */
module Names =
  Stdlib.Set.Make({
    type t = TyVar.t;
    let compare = Poly.compare;
  });
let except = (names: Names.t, bound: list(TyVar.t)): Names.t =>
  Names.filter(x => !List.mem(bound, x, ~equal=TyVar.equal), names);

/* The names in an expression, which depend on it alone: it is asked for them
   again for each definition that it is nested in, and for each curried `poly`
   around it. */
let names_in_parts: ObjectTable.t(Exp.t, Names.t) = ObjectTable.create();

/* The type names in [body] that neither [tp] nor anything in it binds. */
let rec names_under = (tp: TPat.t, body: Any.t): Names.t =>
  except(names_in(body), TPat.tyvars_of(tp))
/* An abstract declaration binds the same head in the following
   items. Parameters bind only in a definition, if there is one. */
and names_from_type =
    (~forward=[], tp: TPat.t, def: option(Typ.t), after: Names.t): Names.t => {
  let here =
    Option.value_map(def, ~default=Names.empty, ~f=t => names_in(Typ(t)));
  switch (TPat.alias_head(tp)) {
  | Some((head, _, params)) =>
    let here = except(here, List.concat_map(params, ~f=TPat.tyvars_of));
    let previous = Option.exists(def, ~f=TPat.in_previous_scope(tp));
    Names.union(
      previous ? here : except(here, [head, ...forward]),
      except(after, [head]),
    );
  | None => Names.union(here, after)
  };
}
/* The variables quantified for a definition are scoped over its parts. */
and names_from_def =
    (line: Any.t, ty: Typ.t, def: Exp.t, after: Names.t): Names.t => {
  List.fold(
    annotated_parts(ty, def),
    ~init=Names.union(names_in(line), after),
    ~f=(names, (part, variables)) =>
    names_in(Exp(part))
    |> except(_, List.map(variables, ~f=fst))
    |> Names.union(names)
  );
}
and names_from_let = (p, def, after) => {
  let (p, def) = SugaredLet.desugar(p, def);
  names_from_def(Pat(p), written_type(p), def, after);
}
and names_from_module = (mp, def, after) =>
  names_from_let(MPat.to_pat(mp), def, after)
/* The type names in [part] that nothing in it binds, by rule 3. */
and names_in = (part: Any.t): Names.t =>
  switch (part) {
  | Exp(e) =>
    /* The condition of an annotated definition can itself be a program.
       Remember each suffix as we leave its scope. */
    let remember = (e, names) => {
      ObjectTable.set(names_in_parts, e, names);
      names;
    };
    let finish = (e: Exp.t, after) =>
      remember(
        e,
        switch (e.term) {
        | TyAlias(tp, def, _) => names_from_type(tp, Some(def), after)
        | Let(p, def, _) => names_from_let(p, def, after)
        | ModuleExp(mp, def, _) => names_from_module(mp, def, after)
        | Theorem(h, def, _) =>
          Names.union(
            names_in(Hyp(h)),
            Names.union(names_in(Exp(def)), after),
          )
        | Use(t, _) => Names.union(names_in(Typ(t)), after)
        | Filter(Filter({ pat, _ }), _)
        | Seq(pat, _) => Names.union(names_in(Exp(pat)), after)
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
        | Forall(_)
        | FixF(_)
        | Ap(_)
        | TypAp(_)
        | DeferredAp(_)
        | If(_)
        | Test(_)
        | HintedTest(_)
        | Closure(_)
        | Parens(_)
        | Projector(_)
        | Cons(_)
        | ListConcat(_)
        | UnOp(_)
        | BinOp(_)
        | BuiltinFun(_)
        | Match(_)
        | TupleExtension(_)
        | Asc(_)
        | Module(_)
        | Filter(Residue(_), _) => assert(false)
        },
      );
    Grammar.fold_program(
      ~body_of=Grammar.program_body,
      ~find=ObjectTable.find(names_in_parts),
      ~enter=Fn.id,
      ~leaf=e => remember(e, compute_names_in(Exp(e))),
      ~finish,
      e,
    );
  /* Any other is as small as a line. */
  | _ => compute_names_in(part)
  }
and compute_names_in = (part: Any.t): Names.t => {
  let found = ref(Names.empty);
  let add = names => found := Names.union(found^, names);
  let f_exp = (continue, e: Exp.t) => {
    switch (e.term) {
    | TypFun(tp, body, _) => add(names_under(tp, Exp(body)))
    | TyAlias(_)
    | Let(_)
    | ModuleExp(_)
    | Theorem(_)
    | Use(_)
    | Filter(Filter(_), _)
    | Seq(_) => add(names_in(Exp(e)))
    | Asc(def, t) => add(names_from_def(Typ(t), t, def, Names.empty))
    | Module(items) =>
      let forward =
        TPat.alias_names(
          List.map(TermBase.module_equations(items), ~f=fst),
        );
      List.fold_right(items, ~init=Names.empty, ~f=(item: Mod.t, after) =>
        switch (item.term) {
        | ModType(tp, def) =>
          names_from_type(~forward, tp, Some(def), after)
        | ModLet(p, def)
        | ModRenamed(_, p, def) => names_from_let(p, def, after)
        | ModuleMod(mp, def) => names_from_module(mp, def, after)
        /* These bind no type name and are not annotated. */
        | Invalid(_)
        | EmptyHole
        | MultiHole(_)
        | ModExp(_) => Names.union(names_in(Mod(item)), after)
        | ModVal(_, value) => Names.union(names_in(Exp(value)), after)
        }
      )
      |> add;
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
    | Forall(_)
    | FixF(_)
    | Ap(_)
    | TypAp(_)
    | DeferredAp(_)
    | If(_)
    | Test(_)
    | HintedTest(_)
    | Filter(Residue(_), _)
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
    switch (Typ.written_term(t)) {
    | Var(x) => add(Names.singleton(x))
    | Path(Select(base, _, _)) =>
      List.iter(TypWalk.path_types(base), ~f=t => add(names_in(Typ(t))))
    | Path(_)
    | ProdProjection(_) => ignore(continue(t): Typ.t)
    | Poly(tp, body)
    | TypAbs(tp, body)
    | Rec(tp, body) => add(names_under(tp, Typ(body)))
    | Sig(s) =>
      let items =
        switch (s) {
        | Open(items) => items
        | Closed(items) => ClosedSig.items(items)
        };
      let forward = TPat.alias_names(TermBase.signature_heads(items));
      List.fold_right(items, ~init=Names.empty, ~f=(item: Sig.t, after) =>
        switch (item.term) {
        | SigHole(_) => after
        | SigType(tp, def) => names_from_type(~forward, tp, def, after)
        /* These bind no type name. */
        | Invalid(_)
        | EmptyHole
        | MultiHole(_)
        | SigLet(_)
        | SigModule(_) => Names.union(names_in(Sig(item)), after)
        }
      )
      |> add;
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
    | TypeMember(_)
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
  | Forall(_) => Around
  /* stands for any of them: `let x : a = ?` elaborates as `typfun a -> ?` */
  | EmptyHole
  /* Outside an application a deferral elaborates to an empty hole. */
  | Deferral(OutsideAp) => Around
  /* A constructor that is not applied has a `poly` type, its schema, and gets a
     `typfun` only where that is not the expected one: `None` is a
     `poly a -> Option(a)`, and no `poly a -> Option([a])`. */
  | Constructor(ctr, ty) =>
    !is_bound_var(ctx, ctr, ty) && !ctr_has_type(ctx, ctr, ty, ana)
      ? Around : Inside([])
  /* Applied, it makes a value of a sum type, also if its type arguments are
     written. A function can return a `poly`. */
  | Ap(_, fn, _) =>
    switch (Exp.ctr_name(fn)) {
    | Some(ctr) when !is_bound_var(ctx, ctr, None) => Around
    | Some(_)
    | None => Inside([Exp(e)])
    }
  /* pass the `poly` on to a part, which is asked in turn */
  | Let(p, def, _) =>
    Inside([Exp(Exp.fresh(Let(p, def, Exp.fresh(EmptyHole))))])
  | Theorem(h, def, _) => Inside([Hyp(h), Exp(def)])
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
  | Deferral(InAp | InApNth(_)) => Inside([])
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
    let site = Typ.recursive_site(ctx, ana);
    let unfolds_again =
      Option.exists(site, ~f=List.mem(chain.unfolded, ~equal=Id.equal));
    Typ.puts_under_typfun(tp, body) && !unfolds_again
      ? Some((
          tp,
          body,
          {
            depth: chain.depth + 1,
            unfolded: Option.to_list(site) @ chain.unfolded,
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
  /* What [ana] says where [body] has one of the variables [vars], each beside its
     variable. A definition that comes back to itself is looked into once.

     It looks into the forms whose parts have places of their own. Not into the
     types under a binder, those of a signature and the arguments of a type that
     is not known: a wrong example is still given where only these disagree. */
  let said_of = (~ctx, ~vars, body, ana) => {
    /* The same pair makes the same demand once, even if it occurs in both
       halves of a tuple at every level. Unfolding changes where we stop. */
    let found = ref([]);
    let rec go = (seen, unfolded, body, ana) =>
      TypWalk.visit_pair(
        seen,
        body,
        ana,
        () => {
          let site = Typ.recursive_site(ctx, body);
          let parts =
            switch (site) {
            | None => go(seen, unfolded)
            | Some(id) => go(TypWalk.beside(seen), [id, ...unfolded])
            };
          switch (Typ.view(ctx, body), Typ.view(ctx, ana)) {
          | (Variable(x, []), _) when List.mem(vars, x, ~equal=TyVar.equal) =>
            found := [(x, ana), ...found^]
          | _
              when
                Option.exists(site, ~f=List.mem(unfolded, ~equal=Id.equal)) =>
            ()
          | (List(body), List(ana)) => parts(body, ana)
          | (Arrow(arg, result), Arrow(ana_arg, ana_result)) =>
            parts(arg, ana_arg);
            parts(result, ana_result);
          | (Prod(entries), Prod(ana_entries)) =>
            List.iter2_exn(entries, ana_entries, ~f=(entry, ana_entry) =>
              parts(TupleEntry.value(entry), TupleEntry.value(ana_entry))
            )
          | (Sum(ctrs), Sum(ana_ctrs)) =>
            List.iter(
              ctrs,
              ~f=
                fun
                | Variant(name, _, Some(arg)) =>
                  ConstructorMap.get_entry(name, ana_ctrs)
                  |> Option.join
                  |> Option.iter(~f=parts(arg))
                | Variant(_, _, None)
                | BadEntry(_) => (),
            )
          /* Two consistent forms share parts only above or under a binder,
             in a signature or in an application with unknown head. */
          | _ => ()
          };
        },
      );
    go(TypWalk.visits_keeping(~after=0), [], body, ana);
    List.rev(found^);
  };
  /* Whether types for [binders] make [body] fit. As it fits with `?` for each of
     them, what is left to ask is that one type can be all that is said of one. */
  let can_fit = (~ctx, binders, body) => {
    let vars = List.concat_map(binders, ~f=TPat.tyvars_of);
    let unknown = List.map(binders, ~f=_ => Typ.temp(Unknown(Internal)));
    Typ.is_consistent(ctx, Typ.subst_many(unknown, binders, body), ana)
    && List.for_all(
         List.Assoc.sort_and_group(
           said_of(~ctx, ~vars, body, ana),
           ~compare=TyVar.compare,
         ),
         ~f=((_, tys)) =>
         Typ.all_consistent(ctx, tys)
       );
  };
  let rec arguments =
          (
            ~ctx,
            ~unfolded: list(Id.t)=[],
            ~outer: list(TPat.t)=[],
            syn: Typ.t,
          )
          : option((int, string)) => {
    let recursive = Option.to_list(Typ.recursive_site(ctx, syn));
    let unfolds_again =
      List.exists(recursive, ~f=List.mem(unfolded, ~equal=Id.equal));
    switch (Typ.view(ctx, syn)) {
    | Poly(_) when unfolds_again => None
    | Poly(tp, _) when TPat.binds_any_number(tp) => None
    | Poly(tp, body) =>
      let examples =
        List.map(TPat.binders_of(tp), ~f=binder =>
          switch (TPat.tyvars_of(binder)) {
          | [name] => example_for(TyVar.written(name))
          /* A binder has one name, or none where it is a hole. */
          | _ => "Int"
          }
        );
      let here = "@<" ++ String.concat(~sep=", ", examples) ++ ">";
      let count = List.length(examples);
      /* Its variables are apart from those that ana is written with. */
      let (ctx, tp, body) = Typ.under_binder(ctx, tp, body);
      let binders = outer @ TPat.binders_of(tp);
      can_fit(~ctx, binders, body)
        ? Some((count, here))
        : Option.map(
            arguments(
              ~ctx,
              ~unfolded=recursive @ unfolded,
              ~outer=binders,
              body,
            ),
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
  switch (Typ.view(ctx, ana)) {
  | Poly(_) => None
  /* Any other type is one that an instance can have. */
  | _ =>
    Option.map(
      arguments(~ctx, syn),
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

let same_scope = (a: scope, b: scope) =>
  phys_equal(a, b)
  || Ctx.shared(a.outside, b.outside)
  && Poly.equal(a.here, b.here)
  && Poly.equal(a.parts, b.parts);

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
      | TheoremEntry(_)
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
                 let is_used = x => List.mem(names, x, ~equal=TyVar.equal);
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

/* Looks through parentheses and projectors. */
let rec split_implicit_poly = (ty: Typ.t): option((TPat.t, Typ.t)) =>
  switch (Typ.written_term(ty)) {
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
  | Path(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | TypeMember(_)
  | Sig(_) => None
  };

let rec under_implicit_polys = (ctx, ty) =>
  switch (Typ.view(ctx, ty)) {
  | Poly(tp, body) when is_implicit_tpat(tp) =>
    let (ctx, _, body) = Typ.under_binder(ctx, tp, body);
    under_implicit_polys(ctx, body);
  | head => head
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
    switch (Typ.written_term(ty)) {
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

let strip_layer = (~keep=_ => false, recurse, continue, e: Exp.t): Exp.t =>
  switch (e.term) {
  /* What is bound to `f` is called `f` on the outermost abstraction only. */
  | TypFun(tp, body, name) when is_implicit_tpat(tp) && !keep(tp) =>
    let body = recurse(body);
    Exp.map_fn_name(written => Option.first_some(written, name), body);
  | TypAp(fn, _) when is_implicit_typap(e) =>
    let fn = recurse(fn);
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
  };

let rec strip_exp_head = e => strip_layer(strip_exp_head, Fun.id, e);

let rec strip_exp_f = (~keep, continue, e) =>
  strip_layer(~keep, strip_exp(~keep), continue, e)
/* At the root of a type in a term: its insides are left alone. */
and strip_typ_f = (~keep, _continue, ty: Typ.t): Typ.t =>
  switch (split_implicit_poly(ty)) {
  | Some((tp, body)) when !keep(tp) => body
  | _ => ty
  }

and strip_any = (~keep=_ => false, a: Any.t): Any.t =>
  TermBase.map_program(
    ~f_exp=strip_exp_f(~keep),
    ~f_typ=strip_typ_f(~keep),
    a,
  )

and strip_exp = (~keep, e: Exp.t): Exp.t =>
  strip_any(~keep, Exp(e)) |> Any.is_exp |> Option.value_exn;
[@for_tests]
let strip_exp = strip_exp(~keep=_ => false);

/* Make the choice before taking out any binder. The scope walk
   reports a binder a declaration would capture, or one exposed
   outside the let that would quantify its header. */
let as_written = (~ctx, ~show_ascriptions, ~show_implicit_quantifiers, any) =>
  if (show_implicit_quantifiers) {
    WrittenNames.apart(~ctx, ~same_type=Typ.equal_up_to_aliases(ctx), any);
  } else {
    let needed = ObjectTable.create();
    let keep = (~exposed, p) =>
      if ((!exposed || show_ascriptions) && is_implicit_tpat(p)) {
        ObjectTable.set(needed, p, ());
      };
    WrittenNames.apart(
      ~ctx,
      ~same_type=Typ.equal_up_to_aliases(ctx),
      ~keep,
      any,
    )
    |> strip_any(~keep=p => Option.is_some(ObjectTable.find(needed, p)));
  };
