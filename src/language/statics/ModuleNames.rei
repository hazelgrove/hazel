/* Which module a name is another name for. `module B = A` and `let b = A` make
   no new module: a type `B.T` is `A.T`. A binding notes it on the ctx entry of
   each variable it binds (Ctx.var_entry's stands_for), read off the definition:
   a module's name or path, also in parentheses, at the end of a block, and in
   the parts of a tuple. An annotation makes a module of its own, as does the
   signature of a module for those of its members it declares, and so does
   what computes one: a call, an `if`, a `case`, an element of a list. */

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
/* Rebase hidden paths on an exported second name. The first path
   left without an owner, if any, is reported at the scope exit. */
let bind_owners:
  (~inner: Ctx.t, StaticsBase.Map.t, Exp.t, Typ.t, list(Typ.t)) =>
  (Typ.t, option(Typ.t));
