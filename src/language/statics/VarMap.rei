/* Variable bindings keyed by name, as an association list -- the shape the
   typing and evaluation contexts are built on.

   `extend` conses and `lookup` takes the first match, so a name bound twice
   resolves to the most recent binding and the earlier one is shadowed rather
   than replaced. Shadowed bindings stay in the list and reappear in
   `to_list`, which is what makes this a scope stack instead of a map. */

[@deriving (show({with_path: false}), sexp, yojson)]
type t_('a) = list((Var.t, 'a));
let empty: t_('a);
let extend: (t_('a), (Var.t, 'a)) => t_('a);
/** The most recent binding of the name. */
let lookup: (t_('a), Var.t) => option('a);
let contains: (t_('a), Var.t) => bool;
let filter: (((Var.t, 'a)) => bool, t_('a)) => t_('a);
/** Newest binding first, shadowed bindings included. */
let to_list: t_('a) => list((Var.t, 'a));
/** Applies the function to the most recent binding of the name only; the
    shadowed ones are left as they were. Unbound names are a no-op. */
let update: (t_('a), Var.t, 'a => 'a) => t_('a);
