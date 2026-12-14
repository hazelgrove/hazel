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
  | Abstract;

type var_entry = {
  /* A value is named by its binding site (see Typ.bind_var), as a type
     variable is: a type's path root names its binder exactly (`m` in
     `m.T`), so a later `m` cannot capture it. An expression looks a value
     up by its written name. */
  name: TyVar.t,
  id: Id.t,
  typ: TermBase.typ_t,
  custom_statics: option(custom_statics),
};

type tvar_entry = {
  name: TyVar.t,
  id: Id.t,
  kind,
};

[@deriving (sexp, yojson)]
type entry =
  | VarEntry(var_entry)
  | ConstructorEntry(var_entry)
  | TVarEntry(tvar_entry)
  | LivelitEntry(LivelitCtx.raw_livelit)
  /* Marks the VarEntry behind it as an implicit module instance
     (Implicits.re); transparent to every lookup. */
  | ImplicitEntry({
      name: Var.t,
      id: Id.t,
    });

[@deriving (show({with_path: false}), sexp, yojson)]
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
let extend_alias: (t, TyVar.t, Id.t, TermBase.Typ.t) => t;
let add_ctrs: (t, TyVar.t, TermBase.Typ.sum_map) => t;
let set_use_mode: (t, option(Operators.mode)) => t;

let lookup_tvar: (t, TyVar.t) => option(kind);
let lookup_tvar_id: (t, TyVar.t) => option(Id.t);
let lookup_alias: (t, TyVar.t) => option(TermBase.Typ.t);
let is_alias: (t, TyVar.t) => bool;
let is_abstract: (t, TyVar.t) => bool;
let lookup_livelit: (t, string) => option(LivelitCtx.raw_livelit);
let lookup_ctr: (t, string) => option(var_entry);

/* Expressions look up written names; resolved type paths use exact names. */
let lookup_var: (t, string) => option(var_entry);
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

/* The next level for opening a type binder in this context. */
let open_level: t => int;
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

/* Mark the innermost binding of a name as an implicit instance. */
let mark_implicit: (t, Var.t) => t;

/* The implicit instances in scope, innermost first: the marked bindings
   whose name still resolves to the marked entry. */
let implicit_instances: t => list(var_entry);
