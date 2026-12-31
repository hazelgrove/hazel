let in_exp: (Environment.t(Exp.t), TermBase.Exp.t) => TermBase.Exp.t;
/* Whether a closure's body is a function, under parentheses and
   ascriptions: one in_exp_keeping_functions leaves a closure. */
let is_function: TermBase.Exp.t => bool;
/* As [in_exp], on the items of a module: the items after a binding that
   its value is substituted into. */
let in_mod_items: (Environment.t(Exp.t), list(Mod.t)) => list(Mod.t);
/* As [in_exp], but a function's closure (or a recursive function's FixF
   with its environment) is left as it is: its environment holds all its
   body needs, and substituting it in copies the code of each function it
   reaches once for each path there. */
let in_exp_keeping_functions:
  (Environment.t(Exp.t), TermBase.Exp.t) => TermBase.Exp.t;
