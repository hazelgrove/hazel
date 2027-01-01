/* Definition forms: the let-like expressions `<kw> <header> in <body>`,
 * whose header scopes over a continuation body. Syntactically these are the
 * Exp-sorted `mk_pre_c(L, P.let_, ...)` rows of Form.rows_of: let, theorem,
 * type, use, module, and the stepper filters (hide/eval/pause/debug).
 *
 * Code that asks "is this a definition, and which part is its body?" (cursor
 * walks, selection, probing, the agent's binding map, cell composition) goes through [parts] rather than listing a subset of these forms
 * by hand. [parts] matches every Exp.term constructor, so a new term form has
 * to decide whether it is a definition form. */

/* The binder of a definition form that names something. */
type binder =
  | Pat(Pat.t) /* let */
  | Hyp(Hyp.t) /* theorem */
  | TPat(TPat.t) /* type */
  | MPat(MPat.t); /* module */

type binding = {
  binder,
  /* What the binder names: a let's def, a theorem's proposition, a type's
     definition, a module's definition. */
  def: Any.t,
};

type t = {
  /* None for the forms that bind nothing: use and the stepper filters. */
  binding: option(binding),
  /* The definition that is evaluated to give the binder its value: a let's
     def and a module's definition. None
     when the header holds a type (type, use), a proposition that is
     substituted but never evaluated (theorem), or a stepper-filter
     pattern. */
  value: option(Exp.t),
  /* The continuation the definition scopes over. */
  body: Exp.t,
  /* The same definition form with its body replaced (same ids). */
  with_body: Exp.t => Exp.t,
};

let parts: Exp.t => option(t);
let body: Exp.t => option(Exp.t);
let binding: Exp.t => option(binding);
let binder_id: binder => Id.t;
let value_pattern: binder => option(Pat.t);
let binding_ids: Exp.t => option((Id.t, Id.t, Id.t));
