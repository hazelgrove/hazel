let in_exp: (Environment.t(Exp.t), TermBase.Exp.t) => TermBase.Exp.t;
let in_pat:
  (
    Environment.t(Exp.t),
    Environment.t(Exp.t),
    Grammar.pat_t(IdTagged.IdTag.t)
  ) =>
  (Environment.t(Exp.t), Pat.t);
let in_typ: (Environment.t(Exp.t), TermBase.Typ.t) => TermBase.Typ.t;
