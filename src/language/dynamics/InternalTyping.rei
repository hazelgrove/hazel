/* Type assignment for internal terms: what elaboration and evaluation
   produce, as opposed to what a user writes, which statics types.

   An internal term carries its types: a function the whole type statics
   gave it, a constructor its type, a cast the type it casts to. So typing
   one infers nothing; each form's type is read off its own annotations, its
   parts' types, and its variables' types in scope (a closure's variables
   are its environment's values). A form whose type would need inference (a
   hole, a deferred application) is unknown.

   [ctx] is the scope the term is typed in: the variables free in it, and
   the aliases its types may name. */

/* A pattern is typed at the type it matches */
[@deriving (show({with_path: false}), sexp, yojson)]
type term =
  | Exp(DHExp.t)
  | Pat(Pat.t);

[@deriving (show({with_path: false}), sexp, yojson)]
type info = {
  term,
  ty: Ty.t,
  /* The uses of the variables free in the term */
  co_ctx: CoCtx.t,
  /* The type a failing cast casts the term to: one its own type is
     inconsistent with */
  failed_cast: option(Ty.t),
};

/* The info of every subterm, by each of its ids */
[@deriving (show({with_path: false}), sexp, yojson)]
type t = Id.Map.t(info);

let mk: (Ctx.t, DHExp.t) => t;

/* The term's own type */
let ty: (Ctx.t, DHExp.t) => Ty.t;

let ty_of: (Id.t, t) => option(Ty.t);

/* The terms a failing cast casts, each by its representative id */
let failed_casts: t => list(Id.t);

/* Empty for an id the map does not have */
let co_ctx_of: (Id.t, t) => CoCtx.t;
