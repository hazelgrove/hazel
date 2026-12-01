let unknown = () => Ty.unknown(Internal);

let meet_all = (ctx: Ctx.t, tys: list(Ty.t)): Ty.t =>
  Ty.meet_all(~empty=unknown(), ctx, tys) |> Option.value(~default=unknown());

let rec ty = (ctx: Ctx.t, d: DHExp.t): Ty.t => {
  let ty = ty(ctx);
  let codomain = f => snd(MatchedTyp.arrow_tolerant(ctx, ty(f)));
  switch (DHExp.term_of(d)) {
  | Atom(a) => Ty.atom(Atom.cls_of_t(a))
  | LabelLit(name) => Ty.temp(Label(name))
  | DrvQuote(_, sort) => Ty.temp(DrvQuoteTy(sort))
  | Test(_)
  | HintedTest(_) => Ty.prod([])
  | ListLit(ds) => Ty.list(meet_all(ctx, List.map(~f=ty, ds)))
  | Cons(hd, tl) => meet_all(ctx, [Ty.list(ty(hd)), ty(tl)])
  | ListConcat(d1, d2) => meet_all(ctx, [ty(d1), ty(d2)])
  | Tuple(entries) =>
    Ty.temp(
      Prod(
        List.map(entries, ~f=entry =>
          switch (entry) {
          | Grammar.Labeled(_, label, d) =>
            switch (Label.name(label)) {
            | Some(name) => Ty.labeled_entry(name, ty(d))
            | None => TyBase.Unlabeled(ty(d))
            }
          | Unlabeled(d) => TyBase.Unlabeled(ty(d))
          }
        ),
      ),
    )
  /* What statics recorded: a constructor's type, a function's type, an
     ascription's type */
  | Constructor(_, Some(Some(t)))
  | Fun(_, _, Some(t), _)
  | Asc(_, t) => Typ.compute(ctx, t)
  | Constructor(_, Some(None) | None)
  | Fun(_, _, None, _) => unknown()
  | TypFun(tp, body, _) => Ty.temp(Poly(Typ.binder_of_tpat(tp), ty(body)))
  | TypAp(f, t) =>
    let (binder, body) = MatchedTyp.poly_pair_tolerant(ctx, ty(f));
    switch (Option.bind(binder, ~f=b => b.term)) {
    | Some(name) => Ty.subst(Typ.compute(ctx, t), name, body)
    | None => body
    };
  | BuiltinFun(name) =>
    switch (
      Option.bind(Var.of_string(name), ~f=x =>
        Ctx.lookup_var(Builtins.ctx_init(None), x)
      )
    ) {
    | Some(entry) => entry.typ
    | None => unknown()
    }
  | Ap(_, f, _) => codomain(f)
  | UnOp(op, _) =>
    switch (Operators.semantics_of_un_op(op)) {
    | Defined(_, out, _) => Ty.atom(Atom.cls_of_kind(out))
    | Undefined(_) => unknown()
    }
  | BinOp(op, _, _) =>
    switch (Operators.semantics_of_bin_op(op)) {
    | Defined(_, _, out, _) => Ty.atom(Atom.cls_of_kind(out))
    | DefinedPoly(Equals | NotEquals) => Ty.atom(Bool)
    | Undefined(_) => unknown()
    }
  | If(_, d1, d2) => meet_all(ctx, [ty(d1), ty(d2)])
  | Match(_, rules) =>
    meet_all(ctx, List.map(rules, ~f=((_, d)) => ty(d)))
  /* Forms whose type is their body's */
  | Closure(_, d)
  | FixF(_, d, _)
  | Parens(d)
  | Projector(_, d)
  | DynamicErrorHole(d, _)
  | Filter(_, d)
  | Seq(_, d)
  | Let(_, _, d)
  | Theorem(_, _, d)
  | TyAlias(_, _, d)
  | Use(_, d)
  | ModuleExp(_, _, d) => ty(d)
  /* Forms whose type depends on bindings or on statics' context */
  | Var(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | Deferral
  | Undefined
  | DeferredAp(_)
  | Dot(_)
  | LivelitName(_)
  | ProofObject(_)
  | Forall(_)
  | TupleExtension(_)
  | Module(_) => unknown()
  };
};
