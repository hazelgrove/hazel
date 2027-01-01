/* Only functions need arrow types in a recursive group. Plain entries
   are evaluated once outside the fixpoint. */
let fits: (Ctx.t, Exp.t, Typ.t) => bool;
let share:
  (~avoid: Lazy.t(list(Var.t)), Exp.t, StaticsBase.Map.t) =>
  (Exp.t, Exp.term => Exp.term, StaticsBase.Map.t);
