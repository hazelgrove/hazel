[@deriving (show({ with_path: false }), sexp, yojson, enumerate, eq)]
type cls =
  | Invalid
  | EmptyHole
  | MultiHole
  | ModLet
  | ModType
  | ModExp
  | ModImport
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
/* The rest of a running module, and the id of the first item at
   which it can be cached. An expression item has no id of its own. */
let suffix_id: t => option(Id.t);
let suffix: list(t) => TermBase.Exp.t;
/* A bare expression item is its expression: they share ids. */
let of_exp: TermBase.Exp.t => t;
/* An item that is a token and no item, as the expression item of that token,
   whose text and error it has; any other item as it is. */
let token_as_exp: t => t;
/* The value pattern a binding item binds: a `let` item's binder, a
   `module` item's name. */
let binder: t => option(Pat.t);
/* The parts of an item as written: what it binds, and what it binds it to.
   A bare expression item is its expression; an evaluated binding has no
   written pattern. */
let pat: t => option(TermBase.Any.t);
let def: t => option(TermBase.Any.t);
/* The value names an item binds for the items after it. */
let import_bindings: TermBase.Exp.t => Binding.s;
let bound_names: t => list(string);
/* The label of the member an item binds under a name: the name itself, unless
   substitution renamed the binder. */
let label: (t, string) => string;
/* The labels of the members a binding item exports. */
let labels: t => list(string);
let local: t => t;
let is_local: t => bool;
let exported: t => list((string, TermBase.Typ.t));
let with_exports: (list((string, TermBase.Typ.t)), t) => t;
/* A single renamed item with its exported names. */
let renamed_as_written:
  (list((string, string)), Pat.t, TermBase.Exp.t) => term;
/* Replace the definition carried by an item. */
let with_def: (t, TermBase.Exp.t) => t;
/* Type declarations are inert; split at the first pending value item. */
let split_pending: list(t) => (list(t), option((t, list(t))));
let modval_defs: list(t) => list(TermBase.Exp.t);
/* A binding of a module's name as the `module` item it reads as; any other item
   as it is. */
let module_item_as_written: t => t;
/* Whether an item may still be a member of any name: a hole, or one that has a hole
   where it binds a name. The hole stays in the module when it has run. */
let is_type_hole: t => bool;
let is_value_hole: t => bool;
let holes: list(t) => Sig.holes;
let is_hole_item: t => bool;
let has_hole_item: list(t) => bool;
/* Whether it is an evaluated binding. */
let has_run: t => bool;
/* Replace the definitions of the evaluated bindings, in order. */
let with_modval_defs: (list(t), list(TermBase.Exp.t)) => list(t);
/* The value bindings of a module: ignore retained type declarations, hole items and
   return None while any value item is still pending. */
let value_bindings: list(t) => option(list((string, TermBase.Exp.t)));
let type_name: t => option(string);
/* Last declaration of each name, by position and definition. */
let type_bindings: list(t) => Core.String.Map.t((int, TermBase.Typ.t));
/* The bindings of two module values paired by name, with the name: None unless
   both are values binding the same names, and neither has a hole item. */
let paired_bindings:
  (list(t), list(t)) =>
  option(list((string, (TermBase.Exp.t, TermBase.Exp.t))));
/* Member [name] of a module, which may be stuck on an item: its value, if an
   evaluated item binds it and no item from the stuck one on binds it again. */
let member: (list(t), string) => option(TermBase.Exp.t);
/* The same of a module that went through `?`: None too if a hole item may bind
   [name] again. */
let member_through_unknown: (list(t), string) => option(TermBase.Exp.t);
/* Record an evaluated binding at the end, replacing any earlier binding of
   [name]. */
let add_modval: (~item: t=?, list(t), string, TermBase.Exp.t) => list(t);
/* Items that are done in front of [rest], what the items after them became,
   without the values that [rest] binds again. In time linear in the items that
   are put there, if [rest] was made by it. */
let in_front: (list(t), ~rest: list(t)) => list(t);
