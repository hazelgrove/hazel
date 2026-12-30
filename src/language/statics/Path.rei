/* RULES (the page, §5). Which thing an expression is, `σ@P`, found from what is
   known of its parts and never from its text:

     x : σ/x      a literal n : Int@n      (Σ@P).m : …@P.m
     e : (ρ → τ)@P and e′ : σ@Q  ⟹  e(e′) : τ/P(Q)
     e : (∀ā.τ)@P  ⟹  e@<σ̄> : τ[σ̄/ā]/P@<σ̄>
     e : ρ@P, S without an abstract type  ⟹  (e : S) : S@P

   where `σ/P` has the path that σ has already, if it has one: `fun i -> A` gives A
   for every i. A tuple, a module, a function and a list have what their parts
   have, and the branches of an `if` or `case` what all of them have. */

let of_var: Ctx.var_entry => Known.t;
let of_literal: Atom.t => Known.t;
let member: (Known.t, string) => Known.t;
let call: (Ctx.t, Known.t, Known.t) => Known.t;
let instantiate: (Ctx.t, Known.t, Typ.t) => Known.t;
let ascribed: (Ctx.t, Typ.t, Known.t) => Known.t;
let common: (Ctx.t, list(Known.t)) => Known.t;

/* The path of an expression, if the modules it names are in scope. */
let here: (Ctx.t, Known.t) => option(Typ.t);

/* The same outside of a scope. A path to what ends there is kept: two things at
   it are one still, until [bind] gives that a name again. */
let leave: (~inner: Ctx.t, ~outer: Ctx.t, Known.t) => Known.t;
/* Where one text stands for many things, as the body of a function and an element
   of a list do, no such path is kept. */
let leave_many: (~inner: Ctx.t, ~outer: Ctx.t, Known.t) => Known.t;

/* What the values of a module that is written out are, each what its binding is. */
let exported:
  (Ctx.t, list((string, Ctx.var_entry))) => list((string, Known.t));

/* What names are known to be that are bound together, at the parts of one
   definition. [scope] has these names. A thing that has gone out of scope is
   called by the first of the places, `x` or `x.m`, that it is at, one that others
   are made from before those. */
let bind:
  (~ctx: Ctx.t, ~scope: Ctx.t, list((TyVar.t, Known.t))) =>
  Ctx.TyVarMap.t(Known.t);

/* The modules in a module, each with a path to it from inside of the module's
   type, [up] signatures further in. */
let places_in: (Ctx.t, ~up: int, Known.t) => list((Typ.t, Typ.t));
