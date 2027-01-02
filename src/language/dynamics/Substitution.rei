let in_exp: (Environment.t(Exp.t), TermBase.Exp.t) => TermBase.Exp.t;
/* Substitute and give the whole result fresh ids, visiting each shared
   type only once across all inserted copies. */
let with_fresh_ids: (Environment.t(Exp.t), Exp.t) => Exp.t;
/* A name protecting a path from a signature member must bind outside
   the whole module. The already evaluated prefix is outside [env]. */
let in_mod_items:
  (~prefix: list(Mod.t)=?, Environment.t(Exp.t), list(Mod.t)) => Exp.t;

/* The derivation terms that this one quotes by name (`$x`), put in place of
   the names. A name that the environment does not have stays. */
let in_drv: (Environment.t(TermBase.Exp.t), Drv.Any.t) => Drv.Any.t;

/* The module [rest], or what is left of it if it is stuck, with [items] before
   its own (Mod.in_front). */
let with_items_in_front: (list(Mod.t), Exp.t) => Exp.t;
