let matches_exp:
  (
    ~denv: Environment.t(Equality.Exp.t),
    Equality.Exp.t,
    ~fenv: Environment.t(Equality.Exp.t),
    Equality.Exp.t
  ) =>
  bool;
let matches:
  (
    ~env: Environment.t(Exp.t),
    ~exp: DHExp.t,
    ~act: FilterAction.t,
    list(TermBase.filter)
  ) =>
  (FilterAction.t, int);
