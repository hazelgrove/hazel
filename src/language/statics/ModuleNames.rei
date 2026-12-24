/* Which module a name is another name for. `module B = A` and `let b = A` make
   no new module: a type `B.T` is `A.T`. A binding notes it on the ctx entry of
   each variable it binds (Ctx.var_entry's stands_for), read off the definition:
   a module's name or path, also in parentheses, at the end of a block, and in
   the parts of a tuple. An annotation makes a module of its own, as does the
   signature of a module for those of its members it declares, and so does
   what computes one: a call, an `if`, a `case`, an element of a list. */

/* [scope], where [pat] is bound to [def], with what each variable of [pat]
   stands for. [def] was analyzed in [ctx], its infos are in the map. The first
   name for a module that is gone (`let (b, c) = (module A = e in (A, A))`) is
   that of a module of its own, the others stand for it; of `(A.I, A)`, the name
   for `A` is the first. [declared]: the variables that a signature around the
   binding gives a type (ModuleHelpers.pat_expectation). */
let note:
  (
    StaticsBase.Map.t,
    ~ctx: Ctx.t,
    ~scope: Ctx.t,
    ~declared: list(Var.t)=?,
    Pat.t,
    Exp.t
  ) =>
  Ctx.t;
