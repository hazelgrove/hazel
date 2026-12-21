let in_exp: (Environment.t(Exp.t), TermBase.Exp.t) => TermBase.Exp.t;
/* As [in_exp], on the items of a module: the items after a binding that
   its value is substituted into. */
let in_mod_items: (Environment.t(Exp.t), list(Mod.t)) => list(Mod.t);
