open Util.OptUtil.Syntax;

/* What an expression names, written as a type to be matched with a pattern as
   the expression's own type is: the path of a module, a tuple type of what the
   parts of a tuple name, or `?` for anything else. */
let nothing = (): Typ.t => Unknown(Internal) |> Typ.temp;

/* The context [e] was analyzed in, and its type. */
let analyzed = (m: StaticsBase.Map.t, e: Exp.t): option((Ctx.t, Typ.t)) =>
  switch (StaticsBase.Map.lookup(Exp.rep_id(e), m)) {
  | Some(InfoExp({ ctx, elab_syn_ty, _ })) => Some((ctx, elab_syn_ty))
  | Some(
      InfoPat(_) | InfoTyp(_) | InfoTPat(_) | InfoDrv(_) | InfoMod(_) |
      InfoSig(_) |
      InfoMPat(_) |
      Secondary(_),
    )
  | None => None
  };

/* [at]: the context and type of [e], if [m] does not have them yet. */
let rec named_by = (~at=?, m: StaticsBase.Map.t, e: Exp.t): Typ.t => {
  let analyzed = () => Option.is_some(at) ? at : analyzed(m, e);
  /* The variable [x] as a path, if it is a module. */
  let variable = (x: string): Typ.t => {
    let path = {
      let* (ctx, _) = analyzed();
      switch (Ctx.newest_var_or_ctr(ctx, x)) {
      | Some(`Var({ name, typ, _ })) when Typ.is_module(ctx, typ) =>
        Some(Typ.canonical_path(ctx, Var(name) |> Typ.temp))
      | Some(`Var(_) | `Ctr(_))
      | None => None
      };
    };
    Option.value_or_thunk(path, ~default=nothing);
  };
  switch (e.term) {
  | Var(x)
  /* A capitalized variable is parsed as a constructor. */
  | Constructor(x, _) => variable(x)
  | Dot(left, { term: Label(label), _ }) =>
    let path = {
      let* left = path_of(m, left);
      let* (ctx, ty) = analyzed();
      Typ.is_module(ctx, ty) ? Some(Typ.project(left, [label])) : None;
    };
    Option.value_or_thunk(path, ~default=nothing);
  | Parens(e)
  | Projector(_, e)
  | Let(_, _, e)
  | TyAlias(_, _, e)
  | ModuleExp(_, _, e)
  | Theorem(_, _, e)
  | Use(_, e)
  | Filter(_, e)
  | Seq(_, e) => named_by(m, e)
  | Tuple(es) => Prod(List.map(es, ~f=named_by(m))) |> Typ.temp
  | TupLabel({ term: Label(label), _ }, e) =>
    TupLabel(Label(label) |> Typ.temp, named_by(m, e)) |> Typ.temp
  | TupLabel(_)
  | Dot(_)
  | Asc(_)
  | Module(_)
  | Ap(_)
  | DeferredAp(_)
  | TypAp(_)
  | If(_)
  | Match(_)
  | ListLit(_)
  | Cons(_)
  | ListConcat(_)
  | TupleExtension(_)
  | Fun(_)
  | TypFun(_)
  | FixF(_)
  | Forall(_)
  | ProofObject(_)
  | Test(_)
  | HintedTest(_)
  | UnOp(_)
  | BinOp(_)
  | BuiltinFun(_)
  | Closure(_)
  | Atom(_)
  | DrvQuote(_)
  | LivelitName(_)
  | Label(_)
  | ExplicitNonlabel
  | Deferral(_)
  | Undefined
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | DynamicErrorHole(_) => nothing()
  };
}
and path_of = (~at=?, m, e): option(Typ.t) => {
  let named = named_by(~at?, m, e);
  Option.is_some(Typ.long_path_root(named)) ? Some(named) : None;
};

/* The path each variable of [pat] is bound to, in the order they are bound. */
let rec paths_of_vars =
        (ctx: Ctx.t, pat: Pat.t, named: Typ.t): list((string, Typ.t)) =>
  switch (pat.term, Typ.term_of(named)) {
  | (Var(x), _) =>
    Option.is_some(Typ.long_path_root(named)) ? [(x, named)] : []
  | (Parens(pat) | Projector(_, pat), _) => paths_of_vars(ctx, pat, named)
  | (TupLabel(_, pat), TupLabel(_, named)) =>
    paths_of_vars(ctx, pat, named)
  | (Tuple(pats), Prod(_)) =>
    let (pats, named, _) =
      LabeledTupleStaticsHelpers.match_entries(
        ctx,
        ~match_tup_label=Pat.match_tup_label,
        ~label=
          (label, (_, pat)) =>
            (
              Some(label),
              TupLabel(Label(label) |> Pat.fresh, pat) |> Pat.fresh,
            ),
        ~expected_labels=
          LabeledTupleStaticsHelpers.expected_labels_of_ana(ctx, named),
        named,
        pats,
      );
    List.concat(
      List.map2_exn(pats, named, ~f=((_, pat)) => paths_of_vars(ctx, pat)),
    );
  | (TupLabel(_) | Tuple(_), _)
  | (
      Asc(_) | Wild | Atom(_) | Constructor(_) | Ap(_) | Cons(_) | ListLit(_) |
      Label(_) |
      ExplicitNonlabel |
      Invalid(_) |
      EmptyHole |
      MultiHole(_),
      _,
    ) =>
    []
  };

/* [path] with the first of [replaced] that it goes through replaced. */
let rec replace_prefix =
        (replaced: list((Typ.t, Typ.t)), path: Typ.t): Typ.t =>
  switch (List.Assoc.find(replaced, path, ~equal=Typ.equal)) {
  | Some(path) => path
  | None =>
    switch (Typ.term_of(path)) {
    | ProdProjection(left, label) =>
      ProdProjection(replace_prefix(replaced, left), label) |> Typ.temp
    /* Nothing is left to go through at a path's root. */
    | _ => path
    }
  };

let rec depth = (path: Typ.t): int =>
  switch (Typ.term_of(path)) {
  | ProdProjection(left, _) => 1 + depth(left)
  /* A path's root. */
  | _ => 0
  };

let note =
    (m: StaticsBase.Map.t, ~ctx: Ctx.t, ~scope: Ctx.t, pat: Pat.t, def: Exp.t)
    : Ctx.t => {
  /* [own]: the variables bound here that are modules of their own, each with
     the path, out of scope, that it is the first name for. */
  let is_bound = (~own, root) =>
    Option.is_some(Ctx.lookup_var_named(ctx, root))
    || List.exists(own, ~f=((_, name)) => TyVar.equal(name, root));
  /* A module before those in it, `P` before `P.A`, whatever the order they are
     bound in: they are named by it. */
  let paths =
    paths_of_vars(ctx, pat, named_by(m, def))
    |> List.stable_sort(~compare=((_, path1), (_, path2)) =>
         Int.compare(depth(path1), depth(path2))
       );
  let (_, notes) =
    List.fold(
      paths,
      ~init=([], []),
      ~f=((own, notes), (x, path)) => {
        let path =
          replace_prefix(
            List.map(own, ~f=((path, name)) =>
              (path, Var(name) |> Typ.temp)
            ),
            path,
          );
        switch (Ctx.lookup_var(scope, x), Typ.long_path_root(path)) {
        | (Some({ name, _ }), Some(root)) =>
          is_bound(~own, root)
            ? (own, [(name, path), ...notes])
            : ([(path, name), ...own], notes)
        | (None, _)
        | (_, None) => (own, notes)
        };
      },
    );
  Ctx.note_modules(~notes, ~ctx, scope);
};
