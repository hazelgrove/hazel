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
  | Abstract
  /* No type: a variable that a definition's annotation has, and that the
     `typfun` the definition writes calls by this name instead
     (ImplicitQuantification.call_otherwise). */
  | Called(string);
[@deriving (show({ with_path: false }), sexp, yojson)]
type var_entry = {
  name: Var.t,
  id: Util.Id.t,
  typ: TermBase.typ_t,
  custom_statics: option(custom_statics),
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type tvar_entry = {
  /* What statics calls the variable: no other in scope has this name. */
  name: TyVar.t,
  /* What the term being read calls it: its binder's name there. A use in the
     term is resolved by this name ([lookup_in_term]). The two differ where
     statics renamed the binder apart from one in scope; and the name in a term
     may itself be a renaming, where elaboration made the term. */
  in_term: TyVar.t,
  id: Util.Id.t,
  kind,
  typ_kind: TypKind.t,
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
let extend_alias:
  (t, TyVar.t, Util.Id.t, ~typ_kind: TypKind.t=?, TermBase.Typ.t) => t;
let index_tail: list(entry) => unit;
/* Whether lookups in CTX reach the indexed tail (for tests). */
let ends_in_indexed_tail: t => bool;
let lookup_tvar_entry: (t, TyVar.t) => option(tvar_entry);
let lookup_tvar: (t, TyVar.t) => option(kind);
let lookup_tvar_id: (t, TyVar.t) => option(Util.Id.t);
/* The kind of the type variable or alias NAME (`Type`, or an arrow kind
   for a type function). */
let lookup_tvar_typ_kind: (t, TyVar.t) => option(TypKind.t);
/* The type variable that [x], a name in the term being read, refers to: the
   innermost whose binder has that very name in the term, under the name
   statics gave it. None when no binder in scope has. */
let lookup_in_term: (t, TyVar.t) => option(TyVar.t);
let lookup_livelit: (t, string) => option(LivelitCtx.raw_livelit);
let get_id: entry => Util.Id.t;
let lookup_var: (t, string) => option(var_entry);
/* The variable, such as a module's, that a capitalized name stands for, though
   it is written as a constructor is: the name's newest binding, if that is a
   variable's. None if it is a constructor's, or if nothing binds the name. */
let shadowing_var: (t, string) => option(var_entry);
let lookup_ctr: (t, string) => option(var_entry);
/* Every constructor entry named NAME, innermost first, for callers that
   disambiguate same-named constructors by the analysis type. */
let lookup_ctrs: (t, string) => list(var_entry);
/* The leftmost alias name of a constructor's result type, through
   `poly`, arrow results, type applications and parentheses. */
let result_head_name_of: TermBase.Typ.t => option(TyVar.t);
/* The entries of a ctx from its newest type entry on: two ctxs for which this
   is one object read every type alike. */
let type_scope: t => list(entry);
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
/* ctx extended with the constructors of alias NAME, whose parameters (one
   list per curried group) quantify each constructor's schema. */
let add_ctrs_with_params:
  (t, TyVar.t, list(list(TermBase.TPat.t)), TermBase.Typ.sum_map) => t;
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
