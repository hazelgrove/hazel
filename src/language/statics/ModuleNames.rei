/* Another name for a module is the same module: after `module B = A` a hidden
   type `B.T` is `A.T`. Which module a name stands for is noted on its context
   entry (Ctx.var_entry's stands_for), read off the definition it is bound to.

   A name for a module is a variable, a member of one (`P.Inner`), either in
   parentheses, and a block that ends in one. An annotation makes a module of
   its own, and so does whatever computes one: a call, an `if`, a `case`, an
   element of a list. It is bound by a `let`, by a `module` item or by the
   pattern of a `case`. */

/* The path of the module [e], analyzed into the map, is a name for, in
   canonical form (Typ.canonical_path); None if it is none. [at] is the context
   and the type of [e] itself, if they are not in the map yet. */
let path_of:
  (~at: (Ctx.t, Typ.t)=?, StaticsBase.Map.t, Exp.t) => option(Typ.t);

/* [scope], the context [pat] was bound in over [ctx], matched with [def],
   analyzed into the map, with the module each variable stands for noted. The
   parts of a tuple are bound to those of the pattern.

   A module that [ctx] does not bind, as the definition bound it itself
   (`let A = e in (A, A)`), has gone out of scope: the first variable bound to
   it is a module of its own, which the others stand for, as do those bound to a
   module in it. */
let note:
  (StaticsBase.Map.t, ~ctx: Ctx.t, ~scope: Ctx.t, Pat.t, Exp.t) => Ctx.t;
