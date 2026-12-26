[@deriving (show({ with_path: false }), sexp, yojson)]
type term =
  | Closure([@show.opaque] Environment.t(Exp.t), t)
  | Filter(TermBase.StepperFilterKind.t, t)
  | Seq1(t, DHExp.t)
  | Seq2(DHExp.t, t)
  | Let1(Pat.t, t, DHExp.t)
  | Let2(Pat.t, DHExp.t, t)
  /* prefix, item whose definition is the hole, suffix */
  | ModuleItem(list(Mod.t), Mod.t, t, list(Mod.t))
  /* Evaluating one definition of a module value. */
  | ModuleVal(list(Mod.t), t, (list(DHExp.t), list(DHExp.t)))
  | Theorem(Pat.t, DHExp.t, t)
  | Fun(Pat.t, t, option(Typ.t), option(Var.t))
  | FixF(Pat.t, t, option(Environment.t(Exp.t)))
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
  | If2(DHExp.t, t, DHExp.t)
  | If3(DHExp.t, DHExp.t, t)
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
  | Parens(t)
  | ListLit(t, (list(DHExp.t), list(DHExp.t)), Typ.t)
  | MultiHole(t, (list(Any.t), list(Any.t)))
  | Cons1(t, DHExp.t, Typ.t)
  | Cons2(DHExp.t, t, Typ.t)
  | ListConcat1(t, DHExp.t, Typ.t)
  | ListConcat2(DHExp.t, t, Typ.t)
  | Asc(t, Typ.t)
  | MatchScrut(t, list((Pat.t, DHExp.t)))
  | MatchRule(
      DHExp.t,
      Pat.t,
      t,
      (list((Pat.t, DHExp.t)), list((Pat.t, DHExp.t))),
    )
and t =
  | Mark
  | Term({
      term,
      ids: list(Id.t),
    });
let compose: (t, DHExp.t) => DHExp.t;
