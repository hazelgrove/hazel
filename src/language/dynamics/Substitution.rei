let in_exp: (Environment.t(Exp.t), TermBase.Exp.t) => TermBase.Exp.t;

let in_exp_bounded:
  (~max_nodes: int, Environment.t(Exp.t), Exp.t) => option(Exp.t);
