/* Which module a name is another name for. `module B = A` and `let b = A` make
   no new module: a type `B.T` is `A.T`. A binding notes it on the ctx entry of
   each variable it binds (Ctx.var_entry's stands_for), read off the definition:
   a module's name or path, also in parentheses, at the end of a block, and in
   the parts of a tuple. A call is stable when its maker and its argument
   are paths, including constants. A signature that hides a member creates a
   new owner, as does an `if`, a `case` or an element of a list. */

type bindings = Ctx.TyVarMap.t((option(Typ.t), Ctx.module_aliases));

let empty: bindings;
/* Only attach a path at the point where the pattern binds that name. */
let at_binder: (bindings, TyVar.t, Ctx.t) => Ctx.t;

/* What each variable of [pat] stands for in [scope], where [pat] is
   bound to [def]. Each comes with the infos of its parts, which say which entry of a
   tuple statics matched with which. [def] was analyzed in [ctx], and [pat]
   against the type of [def]. The first name for a module that is gone
   (`let (b, c) = (module A = e in (A, A))`) is that of a module of its own, the
   others stand for it; of `(A.I, A)`, the name for `A` is the first. [declared]:
   the variables that a signature around the binding gives a type
   (ModuleHelpers.pat_expectation). */
let note:
  (
    ~ctx: Ctx.t,
    ~scope: Ctx.t,
    ~declared: list(Var.t)=?,
    (Pat.t, StaticsBase.Map.t),
    (Exp.t, StaticsBase.Map.t)
  ) =>
  bindings;

/* The identities exported under each module label, before leaving the body. */
let exported:
  (Ctx.t, list((string, Ctx.var_entry))) =>
  list((string, Typ.t, Ctx.module_aliases));

let result_of: Exp.t => Exp.t;
/* Close sibling references and rebase hidden paths on a surviving
   name. Return a path and its lost owner if none survives. */
let leaving:
  (
    ~inner: Ctx.t,
    ~outer: Ctx.t,
    ~siblings: Ctx.TyVarMap.t(Grammar.member_root)=?,
    ~body: Exp.t=?,
    StaticsBase.Map.t,
    Typ.t
  ) =>
  (Typ.t, option((Typ.t, TyVar.t)));

/* Bind the equations that still need an owner on the elaborated
   items. Recover such an equation when rechecking a step. */
let checked_exports:
  (~ctx: Ctx.t, ~body: Exp.t, StaticsBase.Map.t, Typ.t, list(Mod.t)) =>
  (list(Mod.t), list(Sig.t));
