let in_exp: (Environment.t(Exp.t), TermBase.Exp.t) => TermBase.Exp.t;
/* As [in_exp], on the items of a module: the items after a binding that
   its value is substituted into. */
let in_mod_items: (Environment.t(Exp.t), list(Mod.t)) => list(Mod.t);

/* The derivation terms that this one quotes by name (`$x`), put in place of
   the names. A name that the environment does not have stays. */
let in_drv: (Environment.t(TermBase.Exp.t), Drv.Any.t) => Drv.Any.t;

/* The module [rest], or what is left of it if it is stuck, with [items] before
   its own (Mod.in_front). */
let with_items_in_front: (list(Mod.t), Exp.t) => Exp.t;
