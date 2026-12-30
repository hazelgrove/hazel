/* Which module a name is another name for. `module B = A` and `let b = A` make no
   new module: a type `B.T` is `A.T`. A binding notes what is known of its
   definition (Known) on the ctx entry of each variable it binds
   (Ctx.var_entry's known). Path has the rules. */

let empty: Ctx.TyVarMap.t(Known.t);
/* Only attach what is known at the point where the pattern binds that name. */
let at_binder: (Ctx.TyVarMap.t(Known.t), TyVar.t, Ctx.t) => Ctx.t;

/* What is known of each variable of [pat] in [scope], where [pat] is bound to a
   definition of which this is known in [ctx]. The pattern comes with the infos of
   its parts, which say which entry of a tuple statics matched with which. The
   first name for a module that is gone (`let (b, c) = (module A = e in (A, A))`)
   is that of a module of its own, the others stand for it; of `(A.I, A)`, the name
   for `A` is the first. [declared]: the variables that a signature around the
   binding gives a type (ModuleHelpers.pat_expectation). */
let note:
  (
    ~ctx: Ctx.t,
    ~scope: Ctx.t,
    ~declared: list(Var.t)=?,
    (Pat.t, StaticsBase.Map.t),
    Known.t
  ) =>
  Ctx.TyVarMap.t(Known.t);

let result_of: Exp.t => Exp.t;
/* Close sibling references and rebase hidden paths on a surviving
   name. Return a path and its lost owner if none survives. */
let leaving:
  (
    ~inner: Ctx.t,
    ~outer: Ctx.t,
    ~siblings: Ctx.TyVarMap.t(Grammar.member_root)=?,
    ~known: Known.t=?,
    Typ.t
  ) =>
  (Typ.t, option((Typ.t, TyVar.t)));

/* Bind the equations that still need an owner on the elaborated
   items. Recover such an equation when rechecking a step. */
let checked_exports:
  (~ctx: Ctx.t, ~known: Known.t, Typ.t, list(Mod.t)) =>
  (list(Mod.t), list(Sig.t));
