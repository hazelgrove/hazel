/* Lexical bindings used by statics, in scope order. */

[@deriving sexp]
type custom_statics =
  | ToLvs
  | ProjectLabels
  | OmitLabels
  | OmitAllLabels
  | GroupByLabel
  | SelectLabels;

type kind =
  | Singleton(TermBase.typ_t)
  | Abstract
  /* No type: a variable that a definition's annotation has, and that the
     `typfun` the definition writes calls by this name instead
     (ImplicitQuantification.call_otherwise). */
  | Called(string);

type var_entry = {
  /* A value is named by its binding site (see Typ.bind_var), as a type
     variable is: a type's path root names its binder exactly (`m` in
     `m.T`), so a later `m` cannot capture it. An expression looks a value
     up by its written name. */
  name: TyVar.t,
  id: Id.t,
  typ: TermBase.typ_t,
  custom_statics: option(custom_statics),
  /* The module this name is another name for, by its path: `A` after
     `module B = A`, `P.I` after `let b = P.I`. None for a module of its own,
     and for a value that is no module. Written by the module's first name
     (Typ.canonical_path), which is bound where this one is. */
  stands_for: option(TermBase.typ_t),
};

type tvar_entry = {
  /* What statics calls the variable, by the site that binds it: no other in
     scope has this name. */
  name: TyVar.t,
  /* What the term being read calls it: its binder's name there. A use in the
     term is resolved by this name ([lookup_in_term]). A program's binder has
     the name written; one in a term that elaboration made has the name statics
     gave it, or a renaming. */
  in_term: TyVar.t,
  id: Id.t,
  kind,
  typ_kind: TypKind.t,
};

[@deriving (sexp, yojson)]
type entry =
  | VarEntry(var_entry)
  | ConstructorEntry(var_entry)
  | TVarEntry(tvar_entry)
  | LivelitEntry(LivelitCtx.raw_livelit);

[@deriving (show({ with_path: false }), sexp, yojson)]
type t =
  pri {
    use_mode: option(Operators.mode), // None if elaboration has already occurred
    entries: list(entry),
  };

/* Entries are newest first. The use mode is absent after elaboration. */
let of_entries: (~use_mode: option(Operators.mode)=?, list(entry)) => t;
let empty: t;
let empty_pre_elaboration: t;
let empty_post_elaboration: t;

/* Bind names already resolved to their sites by Typ.bind_tvar/bind_var. */
let extend: (t, entry) => t;
let extend_tvar: (t, tvar_entry) => t;
let extend_alias:
  (t, TyVar.t, Id.t, ~typ_kind: TypKind.t=?, TermBase.Typ.t) => t;
/* ctx extended with the constructors of alias NAME, whose parameters (one
   list per curried group) quantify each constructor's schema. */
let add_ctrs_with_params:
  (t, TyVar.t, list(list(TermBase.TPat.t)), TermBase.Typ.sum_map) => t;
let set_use_mode: (t, option(Operators.mode)) => t;
/* ctx where each of these names, the newest bound, is known to stand for that
   module. */
let note_modules: (list((TyVar.t, TermBase.typ_t)), t) => t;

/* Index the builtin entries, the tail every statics ctx ends in, so a
   lookup that reaches them answers in constant time. Builtins calls this
   once, on the list it never changes afterwards; a lookup recognizes the
   tail by physical equality. */
let index_tail: list(entry) => unit;

/* Whether lookups in a ctx reach the indexed tail (for tests). */
let ends_in_indexed_tail: t => bool;

/* [retail(~from, ~onto)] maps a ctx whose entries end in the list [from]
   (physically: a ctx some analysis consed onto it) to the same ctx with
   that tail swapped for [onto], and anything else to None. Rebuilt
   prefixes are shared, so mapping every ctx of a subtree costs the number
   of distinct prefix cells. */
let retail: (~from: list(entry), ~onto: list(entry), t) => option(t);

let lookup_tvar: (t, TyVar.t) => option(kind);
let lookup_tvar_id: (t, TyVar.t) => option(Id.t);
/* The kind of the type variable or alias NAME (`Type`, or an arrow kind
   for a type function). */
let lookup_tvar_typ_kind: (t, TyVar.t) => option(TypKind.t);
/* The type variable that [x], a name in the term being read, refers to: the
   innermost whose binder has that name in the term, under the name statics
   gave it. None when no binder in scope has it. */
let lookup_in_term: (t, TyVar.t) => option(TyVar.t);
/* The same for the root of a path (`x` in `x.T`), which may be a value. A value
   and a type of one name are both in scope: it is the later of the two, but
   neither hides the other where only that one [leads] on. */
let lookup_root_in_term:
  (~leads: entry => bool, t, TyVar.t) => option(TyVar.t);
/* The same for a name as it is written, among the names as they are written. */
let lookup_root_as_written:
  (~leads: entry => bool, t, string) => option(TyVar.t);
let lookup_alias: (t, TyVar.t) => option(TermBase.Typ.t);
let is_alias: (t, TyVar.t) => bool;
let is_abstract: (t, TyVar.t) => bool;
let lookup_livelit: (t, string) => option(LivelitCtx.raw_livelit);
let lookup_ctr: (t, string) => option(var_entry);

/* Expressions look up written names; resolved type paths use exact names. */
let lookup_var: (t, string) => option(var_entry);
let lookup_tvar_named: (t, TyVar.t) => option(tvar_entry);
let lookup_var_named: (t, TyVar.t) => option(var_entry);
let newest_var_or_ctr:
  (t, string) =>
  option(
    [
      | `Var(var_entry)
      | `Ctr(var_entry)
    ],
  );
let newest_tvar_or_var:
  (t, TyVar.t) =>
  option(
    [
      | `TVar(tvar_entry)
      | `Var(var_entry)
    ],
  );
/* Every constructor entry named NAME, innermost first, for callers that
   disambiguate same-named constructors by the analysis type. */
let lookup_ctrs: (t, string) => list(var_entry);
/* The leftmost alias name of a constructor's result type, through
   `poly`, arrow results, type applications and parentheses. */
let result_head_name_of: TermBase.Typ.t => option(TyVar.t);

let get_id: entry => Id.t;
let get_var_entries: t => list(var_entry);
let binding_of: (t, Var.t) => Binding.t;
let is_base_typ: TyVar.t => bool;

/* Remove as many oldest entries as prefix_ctx contains; no prefix check. */
let subtract_prefix: (t, t) => option(t);
/* ctx_after must extend ctx_before. */
let added_bindings: (t, t) => t;
let filter_shadowed: t => t;
let filter_stepper_filter_variables: t => t;

let pp_custom_statics: (Format.formatter, custom_statics) => unit;
let pp_entry: (Format.formatter, entry) => unit;
