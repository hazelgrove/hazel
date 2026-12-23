[@deriving (show({ with_path: false }), sexp, yojson, enumerate, eq)]
type cls =
  | Invalid
  | EmptyHole
  | MultiHole
  | ModLet
  | ModType
  | ModExp
  | ModuleMod
  | ModVal;
include (module type of TermBase.Mod);
let fast_equal: (TermBase.Mod.t, TermBase.Mod.t) => bool;
let equal: (TermBase.Mod.t, TermBase.Mod.t) => bool;
let fast_equal_with_annotations: (TermBase.Mod.t, TermBase.Mod.t) => bool;
let rep_id: t => Id.t;
let fresh: term => t;
let hole: list(TermBase.Any.t) => TermBase.Mod.term;
let cls_of_term: Grammar.mod_term('a) => cls;
let temp: term => t;
/* A bare expression item is its expression: they share ids. */
let of_exp: TermBase.Exp.t => t;
/* The value pattern a binding item binds: a `let` item's binder, a
   `module` item's name. */
let binder: t => option(Pat.t);
/* The parts of an item as written: what it binds, and what it binds it to.
   A bare expression item is its expression; an evaluated binding has no
   written pattern. */
let pat: t => option(TermBase.Any.t);
let def: t => option(TermBase.Any.t);
/* The value names an item binds for the items after it. */
let bound_names: t => list(string);
/* The label of the member an item binds under a name: the name itself, unless
   substitution renamed the binder. */
let label: (t, string) => string;
/* The labels of the members a binding item exports. */
let labels: t => list(string);
/* The item with each renamed binder named by its label, as the member it
   declares: `let y = e`. The items after it, which use the binder's own name,
   are not told (ModuleForms). */
let binding_label: t => t;
/* Replace the definition carried by an item. */
let with_def: (t, TermBase.Exp.t) => t;
/* Type declarations are inert; split at the first pending value item. */
let split_pending: list(t) => (list(t), option((t, list(t))));
/* The values of the evaluated bindings, in order, each without the type a
   signature gave the member, which may say less than the value (`v : ?`). */
let modval_defs: list(t) => list(TermBase.Exp.t);
/* Replace the values of the evaluated bindings, in order. */
let with_modval_defs: (list(t), list(TermBase.Exp.t)) => list(t);
/* The value bindings of a module: ignore retained type declarations and
   return None while any value item is still pending. */
let value_bindings: list(t) => option(list((string, TermBase.Exp.t)));
/* The bindings of two module values paired by name: None unless both are
   values binding the same names. */
let paired_bindings:
  (list(t), list(t)) => option(list((TermBase.Exp.t, TermBase.Exp.t)));
/* Member [name] of a module, which may be stuck on an item: its value, if an
   evaluated item binds it and no item from the stuck one on binds it again. */
let member: (list(t), string) => option(TermBase.Exp.t);
/* Record an evaluated binding at the end, replacing any earlier binding of
   [name]. */
let add_modval: (list(t), string, TermBase.Exp.t) => list(t);
