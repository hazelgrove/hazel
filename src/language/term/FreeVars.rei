/* The names free in a term. The rules are at the top of FreeVars.re. */

module Names: Stdlib.Set.S with type elt = string;

/* Which names can enter the scope of a signature's fixed labels. */
type source =
  | PathRoot
  | Variable
  | Sealed;
type guarded = {
  name: Var.t,
  members: list(Var.t),
  source,
};

type t = {
  vars: Names.t,
  roots: Names.t,
  guarded: list(guarded),
  fixed: Names.t,
  sealed: Names.t,
};

let empty: t;

let union: (t, t) => t;

/* Every name free in the term, of any kind. */
let all: t => Names.t;

/* The value the environment puts in place of a name, if it replaces it. */
let replacement: (Environment.t(Exp.t), Var.t) => option(Exp.t);

/* Terms' names keyed by physical identity. */
module Memo: Stdlib.Hashtbl.S with type key = Exp.t;

type memo;
let create_memo: unit => memo;
/* The captured replacements found since the previous call, dependencies first. */
let take_captured: memo => list(Exp.t);

let exp: (~memo: memo=?, Exp.t) => t;

/* The names free in a sequence of module items, and the names free in the
   suffix after each item (in order, one per item). */
let mod_items_suffixes: (~memo: memo=?, list(Mod.t)) => (t, list(t));

/* Only a value that closes to a variable can replace a written path root. */
let root: (Environment.t(Exp.t), Var.t) => Var.t;
let members: t => list(Var.t);
