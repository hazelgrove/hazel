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
/* A named fact. Its name shadows only other facts. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type theorem_entry = {
  name: Var.t,
  id: Util.Id.t,
  prop: TermBase.exp_t,
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type var_entry = {
  name: Var.t,
  id: Util.Id.t,
  typ: TermBase.typ_t,
  custom_statics: option(custom_statics),
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type tvar_entry = {
  /* What statics calls the variable, by the site that binds it: no other in
     scope has this name. */
  name: TyVar.t,
  /* What the term being read calls it: its binder's name there. A use in the
     term is resolved by this name ([lookup_in_term]). A program's binder has
     the name written; one in a term that elaboration made has the name statics
     gave it, or a renaming. */
  in_term: TyVar.t,
  id: Util.Id.t,
  /* Where the program writes the name: a written binder itself, and for one that
     was inserted, the first place in the annotation it was inserted for
     (IdTagged.place). None for a builtin. It is for showing the variable, and
     says nothing of what it is. */
  written_at: option(Util.Id.t),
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
  | LivelitEntry(LivelitCtx.raw_livelit)
  | TheoremEntry(theorem_entry);
/* Private, as the size has to agree with the entries: build one with `extend`
   and the functions below. It is written without it. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type t =
  pri {
    use_mode: option(Operators.mode),
    entries: list(entry),
    size: int,
  };
let empty: t;
/* The ctx of these entries, the newest first. */
let of_entries: (~use_mode: option(Operators.mode)=?, list(entry)) => t;
let extend: (t, entry) => t;
let extend_theorem: (t, theorem_entry) => t;
let extend_tvar: (t, tvar_entry) => t;
let extend_alias:
  (t, TyVar.t, Util.Id.t, ~typ_kind: TypKind.t=?, TermBase.Typ.t) => t;
let lookup_tvar_entry: (t, TyVar.t) => option(tvar_entry);
let lookup_tvar: (t, TyVar.t) => option(kind);
let lookup_tvar_id: (t, TyVar.t) => option(Util.Id.t);
/* The kind of the type variable or alias NAME (`Type`, or an arrow kind
   for a type function). */
let lookup_tvar_typ_kind: (t, TyVar.t) => option(TypKind.t);
/* The type variable that [x], a name in the term being read, refers to: the
   innermost whose binder has that name in the term, under the name statics
   gave it. None when no binder in scope has it. */
let lookup_in_term: (t, TyVar.t) => option(TyVar.t);
let lookup_livelit: (t, string) => option(LivelitCtx.raw_livelit);
let get_id: entry => Util.Id.t;
let lookup_var: (t, string) => option(var_entry);
/* What a name stands for in an expression: its newest binding. Variables and
   constructors are one namespace there, as a module's name is written as a
   constructor's is, so a later binding of either kind shadows an earlier one
   of the other. In a pattern a capitalized name is always a constructor
   (`lookup_ctr`), and types have a namespace of their own. */
type value =
  | Variable(var_entry)
  | Constructor(var_entry);
let lookup_value: (t, string) => option(value);
let lookup_ctr: (t, string) => option(var_entry);
/* Every constructor entry named NAME, innermost first, for callers that
   disambiguate same-named constructors by the analysis type. */
let lookup_ctrs: (t, string) => list(var_entry);
/* The leftmost alias name of a constructor's result type, through
   `poly`, arrow results, type applications and parentheses. */
let result_head_name_of: TermBase.Typ.t => option(TyVar.t);
/* The entries of a ctx from the newest on that a type, or an expression in one,
   can name: a type, or a capitalized name, which is a module's or a
   constructor's. Two ctxs for which this is one object read every type alike. */
let type_scope: t => list(entry);
/* [retail(~from, ~onto)] maps a ctx that extends FROM (physically: a ctx some
   analysis consed onto its entries) to ONTO extended by the same entries, and
   anything else to None. It is for repairing every ctx of an analyzed subtree
   at once, so the rebuilt ctxs are memoized and shared: mapping them all
   costs the number of distinct prefix cells, not the sum of their lengths. */
let retail: (~from: t, ~onto: t, t) => option(t);
let is_alias: (t, TyVar.t) => bool;
let is_abstract: (t, TyVar.t) => bool;
let lookup_alias: (t, TyVar.t) => option(TermBase.Typ.t);
/* ctx extended with the constructors of alias NAME, whose parameters (one
   list per curried group) quantify each constructor's schema. */
let add_ctrs_with_params:
  (t, TyVar.t, list(list(TermBase.TPat.t)), TermBase.Typ.sum_map) => t;
/* ctx with the types F gives in place of its entries' types (an alias's being
   its definition), or None to keep one. F goes from the newest entry to the
   oldest, passing on what it accumulates. */
let retype:
  (t, ~init: 'acc, ~f: ('acc, entry) => ('acc, option(TermBase.typ_t))) => t;
let set_use_mode: (t, option(Operators.mode)) => t;
let added_bindings: (t, t) => t;
let filter_shadowed: t => t;
let filter_stepper_filter_variables: t => t;
let is_base_typ: TyVar.t => bool;
let empty_pre_elaboration: t;
let empty_post_elaboration: t;
let binding_of: (t, Var.t) => Binding.t;
let get_var_entries: t => list(var_entry);
let get_theorem_entries: t => list(theorem_entry);
