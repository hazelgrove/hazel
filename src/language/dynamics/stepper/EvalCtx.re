open Util;

[@deriving (show({ with_path: false }), sexp, yojson)]
type term =
  | Closure([@show.opaque] Environment.t(Exp.t), t)
  | Filter(TermBase.StepperFilterKind.t, t)
  | Seq1(t, DHExp.t)
  | Let1(Pat.t, t, DHExp.t)
  /* prefix, item whose definition is the hole, suffix */
  | ModuleItem(list(Mod.t), Mod.t, t, list(Mod.t))
  /* Evaluating one definition of a module value. */
  | ModuleVal(list(Mod.t), t, (list(DHExp.t), list(DHExp.t)))
  | TypAp(t, Typ.t)
  | Ap1(Operators.ap_direction, t, DHExp.t)
  | Ap2(Operators.ap_direction, DHExp.t, t)
  | DeferredAp1(t, list(TupleEntry.t(DHExp.t)))
  | DeferredAp2(
      DHExp.t,
      TupleEntry.t(t),
      (list(TupleEntry.t(DHExp.t)), list(TupleEntry.t(DHExp.t))),
    )
  | If1(t, DHExp.t, DHExp.t)
  | UnOp(Operators.op_un, t)
  | BinOp1(Operators.op_bin, t, DHExp.t)
  | BinOp2(Operators.op_bin, DHExp.t, t)
  | TupleExtension1(t, DHExp.t)
  | TupleExtension2(DHExp.t, t)
  /* the entry being evaluated, with its label */
  | Tuple(
      TupleEntry.t(t),
      (list(TupleEntry.t(DHExp.t)), list(TupleEntry.t(DHExp.t))),
    )
  | Dot(t, TermBase.Label.t)
  | Test(t)
  | HintedTest(t, DHExp.t)
  | ListLit(t, (list(DHExp.t), list(DHExp.t)), Typ.t)
  | Cons1(t, DHExp.t, Typ.t)
  | Cons2(DHExp.t, t, Typ.t)
  | ListConcat1(t, DHExp.t, Typ.t)
  | ListConcat2(DHExp.t, t, Typ.t)
  | Asc(t, Typ.t)
  | MatchScrut(t, list((Pat.t, DHExp.t)))
and t =
  | Mark
  | Term({
      term,
      ids: list(Id.t),
    });

let rec compose = (ctx: t, d: DHExp.t): DHExp.t => {
  switch (ctx) {
  | Mark => d
  | Term({ term, ids }) =>
    let wrap = DHExp.mk(ids);
    switch (term) {
    | Closure(env, ctx) =>
      let d = compose(ctx, d);
      Closure(env, d) |> wrap;
    | Filter(flt, ctx) =>
      let d = compose(ctx, d);
      Filter(flt, d) |> wrap;
    | Seq1(ctx, d2) =>
      let d1 = compose(ctx, d);
      Seq(d1, d2) |> wrap;
    | Ap1(dir, ctx, d2) =>
      let d1 = compose(ctx, d);
      Ap(dir, d1, d2) |> wrap;
    | Ap2(dir, d1, ctx) =>
      let d2 = compose(ctx, d);
      Ap(dir, d1, d2) |> wrap;
    | DeferredAp1(ctx, d2s) =>
      let d1 = compose(ctx, d);
      DeferredAp(d1, d2s) |> wrap;
    | DeferredAp2(d1, ctx, (ld, rd)) =>
      let entry = TupleEntry.map(ctx => compose(ctx, d), ctx);
      DeferredAp(d1, List.rev_append(ld, [entry, ...rd])) |> wrap;
    | If1(ctx, d2, d3) =>
      let d' = compose(ctx, d);
      If(d', d2, d3) |> wrap;
    | Test(ctx) =>
      let d1 = compose(ctx, d);
      Test(d1) |> wrap;
    | HintedTest(ctx, h) =>
      let d1 = compose(ctx, d);
      HintedTest(d1, h) |> wrap;
    | UnOp(op, ctx) =>
      let d1 = compose(ctx, d);
      UnOp(op, d1) |> wrap;
    | BinOp1(op, ctx, d2) =>
      let d1 = compose(ctx, d);
      BinOp(op, d1, d2) |> wrap;
    | BinOp2(op, d1, ctx) =>
      let d2 = compose(ctx, d);
      BinOp(op, d1, d2) |> wrap;
    | TupleExtension1(ctx, d2) =>
      let d1 = compose(ctx, d);
      TupleExtension(d1, d2) |> wrap;
    | TupleExtension2(d1, ctx) =>
      let d2 = compose(ctx, d);
      TupleExtension(d1, d2) |> wrap;
    | Cons1(ctx, d2, ty) =>
      let d1 = compose(ctx, d);
      Cons(d1, d2, ty) |> wrap;
    | Cons2(d1, ctx, ty) =>
      let d2 = compose(ctx, d);
      Cons(d1, d2, ty) |> wrap;
    | ListConcat1(ctx, d2, ty) =>
      let d1 = compose(ctx, d);
      ListConcat(d1, d2, ty) |> wrap;
    | ListConcat2(d1, ctx, ty) =>
      let d2 = compose(ctx, d);
      ListConcat(d1, d2, ty) |> wrap;
    | Dot(ctx, l) =>
      let d1 = compose(ctx, d);
      Dot(d1, l) |> wrap;
    | Tuple(ctx, (ld, rd)) =>
      let entry = TupleEntry.map(ctx => compose(ctx, d), ctx);
      Tuple(List.rev_append(ld, [entry, ...rd])) |> wrap;
    | ListLit(ctx, (ld, rd), ty) =>
      let d = compose(ctx, d);
      ListLit((List.rev_append(ld, [d, ...rd]), ty)) |> wrap;
    | Let1(dp, ctx, d2) =>
      let d = compose(ctx, d);
      Let(dp, d, d2) |> wrap;
    | ModuleItem(prefix, item, ctx, suffix) =>
      let d = compose(ctx, d);
      Module(prefix @ [Mod.with_def(item, d)] @ suffix) |> wrap;
    | ModuleVal(items, ctx, (ld, rd)) =>
      let d = compose(ctx, d);
      Module(Mod.with_modval_defs(items, List.rev_append(ld, [d, ...rd])))
      |> wrap;
    | Asc(ctx, ty1) =>
      let d = compose(ctx, d);
      Asc(d, ty1) |> wrap;
    | MatchScrut(ctx, rules) =>
      let d = compose(ctx, d);
      Match(d, rules) |> wrap;
    | TypAp(ctx, ty) =>
      let d = compose(ctx, d);
      TypAp(d, ty) |> wrap;
    };
  };
};
