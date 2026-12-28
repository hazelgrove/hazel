let in_exp: (Environment.t(Exp.t), TermBase.Exp.t) => TermBase.Exp.t;

let in_exp_bounded:
  (~max_nodes: int, Environment.t(Exp.t), Exp.t) => option(Exp.t);

/* The derivation terms that this one quotes by name (`$x`), put in place of
   the names. A name that the environment does not have stays. */
let in_drv: (Environment.t(TermBase.Exp.t), Drv.Any.t) => Drv.Any.t;
