/* RULES (the page, §5). Which thing an expression is, `σ@P`, found from what is
   known of its parts and never from its text:

     x : σ/x      a literal n : Int@n      (Σ@P).m : …@P.m      ((…, l=σ, …)@P).l : σ/P.l
     e : (ρ → τ)@P and e′ : σ@Q  ⟹  e(e′) : τ/P(Q)
     e : (∀ā.τ)@P  ⟹  e@<σ̄> : τ[σ̄/ā]/P@<σ̄>
     e : ρ@P, S without an abstract type  ⟹  (e : S) : S@P

   where `σ/P` has the path that σ has already, if it has one: `fun i -> A` gives A
   for every i. A tuple, a module, a function and a list have what their parts
   have, and the branches of an `if` or `case` what all of them have. */

let of_var: Ctx.var_entry => Known.t;
let function_result: (~bound: option(TyVar.t), Known.t) => Known.t;
let function_path:
  (
    ~outer: Ctx.t,
    ~inner: Ctx.t,
    ~pat: Pat.t,
    ~parameter: unit => Known.t,
    ~input: Typ.t,
    ~typ: Typ.t,
    ~bound: option(TyVar.t),
    ~body: Known.t,
    Known.t
  ) =>
  Known.t;
let of_literal: Atom.t => Known.t;
let member: (Known.t, string) => Known.t;
let entry: (Ctx.t, Typ.t, Known.t, int) => Known.t;
let call: (Ctx.t, Known.t, option(Typ.argument)) => Known.t;
let instantiate: (Ctx.t, Known.t, Typ.t) => Known.t;
let ascribed: (Ctx.t, Typ.t, Known.t) => Known.t;
/* The branches of the `if` or `case` with the id [branching], that have these types
   and of which this is known. Their types and what is known of them are joined as they
   are [outside], where each thing that a branch hides is a vector ([Thing]). */
type branches = {
  joining: Typ.joining,
  branching: Id.t,
  outside: list(Typ.leaving),
};
let branches:
  (Ctx.t, ~ana: Typ.t, ~branching: Id.t, list((Typ.t, Known.t))) => branches;
/* What all of these things know, of the type that theirs are joined to: the
   [branches], or without them the elements of a list. */
let common: (~branches: branches=?, Ctx.t, Typ.t, list(Known.t)) => Known.t;

/* The path of an expression, if the modules it names are in scope. */
let here: (Ctx.t, Known.t) => option(Typ.t);

/* RULE (the page, §6, members). What the values of a module that is written out
   are: each is its binding `m′`, or what that is a second name of. Any of them can be
   asked for, a number too, as in `F(r.n)`. */
type export = ((string, Known.t), option(Typ.t));
let exported:
  (Ctx.TyVarMap.t(Known.t), list((string, Ctx.var_entry))) => list(export);

/* What names are known to be that are bound together, at the parts of one
   definition that is in [ctx], by first names. [scope] has the names. */
let bind:
  (~ctx: Ctx.t, ~scope: Ctx.t, list((TyVar.t, Known.t))) =>
  Ctx.TyVarMap.t(Known.t);

/* The type of a module that is written out, of whose members this is known. */
let module_path:
  (Ctx.t, ~holes: Sig.holes, list(export), list(Sig.t), Typ.t, Known.t) =>
  Known.t;
let of_members:
  (Ctx.t, ~siblings: Ctx.TyVarMap.t(Grammar.member_root), Known.t, Typ.t) =>
  Typ.t;

/* RULE (the page, §6, two ends). The body of a function and an element of a list
   stand for many things, so no name of a thing that has ended there goes out. Such
   a name is one that neither the scope [ctx] nor the expected type [ana] speaks of,
   as a type has its names from these or from what is hidden inside.

   What a type asks of `n` is asked of the result, if that is `n`, or else of the first
   member that is `n` and shows it, in the nearest signature around the type that has
   one, below an arrow too, a shorter way first and then by the names; as an
   argument, of the first that the function takes. What no member shows is an error,
   if the type needs it (Definition.needs) and what is [expected] of it has no `?`, and
   else it is `?`. An `@` of what has no place is forgotten. What has a gap, or a member
   before its own that can be it by a hole, is `[·]` ([Thing]). [only_type]: whether
   errors are not kept. Then what is lost is not `?`, but stays hidden.

   [inner]: the scope that ends, if only its own names end with it. What its entries
   speak of had ended before. */
type lost = {
  path: Typ.t,
  /* The first name in it that has ended and that the type needs. */
  owner: TyVar.t,
};
type ending = {
  /* For each type that the result has, as elaborated or not. */
  typ: Typ.t => (Typ.t, option(lost)),
  known: Known.t,
};
let result:
  (
    ~argument: TyVar.t=?,
    ~leave: Known.t => Known.t=?,
    ~ctx: Ctx.t,
    ~inner: Ctx.t=?,
    ~only_type: bool,
    ~ana: Typ.t,
    ~expected: Typ.t,
    ~typ: Typ.t,
    Known.t
  ) =>
  ending;
