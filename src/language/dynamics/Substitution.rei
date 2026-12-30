let in_exp: (Environment.t(Exp.t), TermBase.Exp.t) => TermBase.Exp.t;

/* The derivation terms that this one quotes by name (`$x`), put in place of
   the names. A name that the environment does not have stays. */
let in_drv: (Environment.t(TermBase.Exp.t), Drv.Any.t) => Drv.Any.t;

/* Substitute and freshen the whole result. The hook sees source IDs,
   which may occur more than once if a binding is used several times. */
let finish:
  (~before_freshen: Exp.t => Exp.t, Environment.t(Exp.t), Exp.t) => Exp.t;
