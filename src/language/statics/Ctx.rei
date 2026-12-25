[@deriving (show({ with_path: false }), sexp, yojson)]
type custom_statics =
  | ToLvs
  | ProjectLabels
  | OmitLabels
  | OmitAllLabels
  | GroupByLabel
  | SelectLabels;
[@deriving (show({ with_path: false }), sexp, yojson)]
type kind =
  | Singleton(TermBase.typ_t)
  | Abstract;
[@deriving (show({ with_path: false }), sexp, yojson)]
type var_entry = {
  name: Var.t,
  id: Util.Id.t,
  typ: TermBase.typ_t,
  custom_statics: option(custom_statics),
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type tvar_entry = {
  name: TyVar.t,
  id: Util.Id.t,
  kind,
};
type node_or_list =
  | Node(Virtual_dom.Vdom.Node.t)
  | List(list(Virtual_dom.Vdom.Node.t));
[@deriving (show({ with_path: false }), sexp, yojson)]
type entry =
  | VarEntry(var_entry)
  | ConstructorEntry(var_entry)
  | TVarEntry(tvar_entry)
  | LivelitEntry(LivelitCtx.raw_livelit);
[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  use_mode: option(Operators.mode),
  entries: list(entry),
};
let empty: t;
let extend: (t, entry) => t;
let extend_tvar: (t, tvar_entry) => t;
let extend_alias: (t, TyVar.t, Util.Id.t, TermBase.Typ.t) => t;
let index_tail: list(entry) => unit;
/* Whether lookups in CTX reach the indexed tail (for tests). */
let ends_in_indexed_tail: t => bool;
let lookup_tvar: (t, TyVar.t) => option(kind);
let lookup_tvar_id: (t, TyVar.t) => option(Util.Id.t);
let lookup_livelit: (t, string) => option(LivelitCtx.raw_livelit);
let get_id: entry => Util.Id.t;
let lookup_var: (t, string) => option(var_entry);
/* The variable, such as a module's, that a capitalized name stands for, though
   it is written as a constructor is: the name's newest binding, if that is a
   variable's. None if it is a constructor's, or if nothing binds the name. */
let shadowing_var: (t, string) => option(var_entry);
let lookup_ctr: (t, string) => option(var_entry);
/* [retail(~from, ~onto)] maps a ctx whose entries end in the list FROM
   (physically: a ctx some analysis consed onto it) to the same ctx with
   that tail swapped for ONTO, and anything else to None. It is for
   repairing every ctx of an analyzed subtree at once, so the rebuilt
   prefixes are memoized and shared: mapping them all costs the number of
   distinct prefix cells, not the sum of their lengths. */
let retail: (~from: list(entry), ~onto: list(entry), t) => option(t);
let is_alias: (t, TyVar.t) => bool;
let is_abstract: (t, TyVar.t) => bool;
let lookup_alias: (t, TyVar.t) => option(TermBase.Typ.t);
let add_ctrs: (t, TyVar.t, TermBase.Typ.sum_map) => t;
let set_use_mode: (t, option(Operators.mode)) => t;
let subtract_prefix: (t, t) => option(t);
let added_bindings: (t, t) => t;
/* Entries added_bindings has stepped over looking for the old list (for
   tests: Test_CtxIndex holds it to the bindings added). */
let added_bindings_steps: ref(int);
let filter_shadowed: t => t;
let filter_stepper_filter_variables: t => t;
let is_base_typ: TyVar.t => bool;
let empty_pre_elaboration: t;
let empty_post_elaboration: t;
let binding_of: (t, Var.t) => Binding.t;
let get_var_entries: t => list(var_entry);
