let matches:
  (
    ~env: Environment.t(Exp.t),
    ~exp: DHExp.t,
    ~act: FilterAction.t,
    list(TermBase.filter)
  ) =>
  (FilterAction.t, int);
