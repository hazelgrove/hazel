let rec append_exp = (e1: Language.Exp.t, e2: Language.Exp.t): Language.Exp.t => {
  let mk = (term, e1): Language.Exp.t => {
    term,
    annotation:
      Language.IdTagged.IdTag.mk(
        Language.IdTagged.ids(e1),
        Language.IdTagged.IdTag.empty_secondary,
      ),
  };
  let mk_fresh = (term): Language.Exp.t => {
    term,
    annotation:
      Language.IdTagged.IdTag.mk(
        [Haz3lcore.Id.mk()],
        Language.IdTagged.IdTag.empty_secondary,
      ),
  };
  /* Thread e2 into the body of a definition form (DefForm: let, theorem,
     type, use, module, filters), so the prelude's bindings scope over it;
     otherwise sequence it after e1. */
  switch (Language.DefForm.map_body(~f=ebody => append_exp(ebody, e2), e1)) {
  | Some(e1') => mk(e1'.term, e1)
  | None =>
    switch (e1.term) {
    | Seq(e11, e12) =>
      let e12' = append_exp(e12, e2);
      mk(Seq(e11, e12'), e1);
    | EmptyHole
    | Invalid(_)
    | MultiHole(_)
    | DynamicErrorHole(_)
    | Undefined
    | Deferral(_)
    | Atom(_)
    | DrvQuote(_)
    | ListLit(_)
    | TupleExtension(_)
    | ExplicitNonlabel
    | Constructor(_)
    | Closure(_)
    | Fun(_)
    | TypFun(_)
    | FixF(_)
    | Forall(_)
    | Tuple(_)
    | TupLabel(_)
    | Label(_)
    | Dot(_)
    | Var(_)
    | Ap(_)
    | TypAp(_)
    | DeferredAp(_)
    | If(_)
    | Test(_)
    | HintedTest(_)
    | Parens(_)
    | Projector(_)
    | Cons(_)
    | ListConcat(_)
    | LivelitName(_)
    | UnOp(_)
    | BinOp(_)
    | BuiltinFun(_)
    | Asc(_)
    | ProofObject(_)
    | Module(_)
    | Match(_)
    /* definition forms are handled by map_body above */
    | Let(_)
    | Theorem(_)
    | TyAlias(_)
    | Use(_)
    | ModuleExp(_)
    | Filter(_) => mk_fresh(Seq(e1, e2))
    }
  };
};
