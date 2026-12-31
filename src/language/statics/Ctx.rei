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
/* A named fact. Its name shadows only other facts. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type theorem_entry = {
  name: Var.t,
  id: Util.Id.t,
  prop: TermBase.exp_t,
};

type var_entry = {
  /* A value is named by its binding site (see Typ.bind_var), as a type
     variable is: a type's path root names its binder exactly (`m` in
     `m.T`), so a later `m` cannot capture it. An expression looks a value
     up by its written name. */
  name: TyVar.t,
  /* The binder in the term. A copy has its own [name] but keeps this
     site for paths resolved before substitution. */
  id: Id.t,
  typ: TermBase.typ_t,
  custom_statics: option(custom_statics),
  /* Which thing it is, if that has another name, a first one: after
     `let f = make and module B = A`, f(B) is make(A). What is a thing of its own
     says nothing here ([at] is None), but can say it of its parts: P.I is A after
     `module P = { module I = A }`. The paths can be used where the name can. */
  known: Known.t,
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
  id: Util.Id.t,
  /* Where the program writes the name: a written binder itself, and for one that
     was inserted, the first place in the annotation it was inserted for
     (IdTagged.place). None for a builtin. It is for showing the variable, and
     says nothing of what it is. */
  written_at: option(Util.Id.t),
  kind,
  typ_kind: TypKind.t,
};

[@deriving (sexp, yojson)]
type entry =
  | VarEntry(var_entry)
  | ConstructorEntry(var_entry)
  | TVarEntry(tvar_entry)
  | LivelitEntry(LivelitCtx.raw_livelit)
  | TheoremEntry(theorem_entry);

/* Maps by the name of a binding. */
module TyVarMap: {
  type t('a);
  let empty: t('a);
  let is_empty: t('a) => bool;
  let update: (t('a), TyVar.t, ~f: option('a) => 'a) => t('a);
  let set: (t('a), ~key: TyVar.t, ~data: 'a) => t('a);
  let find: (t('a), TyVar.t) => option('a);
  let mem: (t('a), TyVar.t) => bool;
  let remove: (t('a), TyVar.t) => t('a);
  let iteri: (t('a), ~f: (~key: TyVar.t, ~data: 'a) => unit) => unit;
};

/* Private, as the size has to agree with the entries: build one with `extend`
   and the functions below. It is written without it. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type t =
  pri {
    use_mode: option(Operators.mode), // None if elaboration has already occurred
    entries: list(entry),
    size: int,
    /* Names declared by surrounding modules and signatures, for the hint
       at an unbound type name. These introduce no bindings. */
    type_items: list(string),
  };

/* Entries are newest first. The use mode is absent after elaboration. */
let of_entries: (~use_mode: option(Operators.mode)=?, list(entry)) => t;
let with_type_items: (t, list(string)) => t;
let at_type_item: (t, string) => t;
let empty: t;
let empty_pre_elaboration: t;
let empty_post_elaboration: t;

/* Bind names already resolved to their sites by Typ.bind_tvar/bind_var. */
let extend: (t, entry) => t;
let extend_theorem: (t, theorem_entry) => t;
let extend_tvar: (t, tvar_entry) => t;
let extend_alias:
  (t, TyVar.t, Id.t, ~typ_kind: TypKind.t=?, TermBase.Typ.t) => t;
/* The type at which a constructor with the given payload can be
   instantiated. Its family can be named by a path. */
let constructor_schema:
  (TermBase.Typ.t, list(list(TermBase.TPat.t)), option(TermBase.Typ.t)) =>
  TermBase.Typ.t;
/* ctx extended with the constructors of alias NAME, whose parameters (one
   list per curried group) quantify each constructor's schema. */
let add_ctrs_with_params:
  (t, TyVar.t, list(list(TermBase.TPat.t)), TermBase.Typ.sum_map) => t;
let set_use_mode: (t, option(Operators.mode)) => t;
/* ctx where this is known of each of these names, the newest bound. */
let note_known: (TyVarMap.t(Known.t), t) => t;

/* Whether a value of type [ty] may be a module, as far as the form of [ty]
   tells: a name may stand for the type of one. */
let may_be_module: TermBase.typ_t => bool;
/* From the newest type or value binding on. A value can also hide a path
   root. Two ctxs for which this is one object read every type alike. */
let type_scope: t => list(entry);
/* From the newest type, possible module or maker, or binding
   that hides a root. Normal forms of resolved types depend on these. */
let normal_scope: t => list(entry);
/* From the newest binding of one of these names on, none if no one is bound. What
   a binding says names only what was bound before it. So a type with these names
   means the same in two ctxs for which this is one object. */
let scope_of: (t, list(TyVar.t)) => list(entry);
/* [retail(~from, ~onto)] maps a ctx that extends [from] (physically: a ctx some
   analysis consed onto its entries) to [onto] extended by the same entries, and
   anything else to None. It is for repairing every ctx of an analyzed subtree
   at once, so the rebuilt ctxs are memoized and shared: mapping them all
   costs the number of distinct prefix cells, not the sum of their lengths. */
let retail: (~from: t, ~onto: t, t) => option(t);

let lookup_tvar_entry: (t, TyVar.t) => option(tvar_entry);
let lookup_tvar: (t, TyVar.t) => option(kind);
let lookup_tvar_as_written: (t, string) => option(TyVar.t);
let lookup_tvar_id: (t, TyVar.t) => option(Id.t);
/* The kind of the type variable or alias NAME (`Type`, or an arrow kind
   for a type function). */
let lookup_tvar_typ_kind: (t, TyVar.t) => option(TypKind.t);
/* The type variable that [x], a name in the term being read, refers to: the
   innermost whose binder has that name in the term, under the name statics
   gave it. None when no binder in scope has it. */
let lookup_in_term: (t, TyVar.t) => option(TyVar.t);
let lookup_alias: (t, TyVar.t) => option(TermBase.Typ.t);
let is_alias: (t, TyVar.t) => bool;
let is_abstract: (t, TyVar.t) => bool;
let lookup_livelit: (t, string) => option(LivelitCtx.raw_livelit);
let lookup_ctr: (t, string) => option(var_entry);

/* Expressions look up written names; resolved type paths use exact names. */
let lookup_var: (t, string) => option(var_entry);
/* A written module path can also refer to an evaluated item (PathRoot). */
let lookup_module_root: (t, string) => option(var_entry);
let lookup_root_in_term: (t, TyVar.t) => option(TyVar.t);
let lookup_var_named: (t, TyVar.t) => option(var_entry);
/* What a name stands for in an expression: its newest binding. Variables and
   constructors are one namespace there, as a module's name is written as a
   constructor's is, so a later binding of either kind shadows an earlier one
   of the other. In a pattern a capitalized name is always a constructor
   (`lookup_ctr`), and types have a namespace of their own. */
type value =
  | Variable(var_entry)
  | Constructor(var_entry);
let lookup_value: (t, string) => option(value);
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

/* ctx_after must extend ctx_before. */
let added_bindings: (t, t) => t;

/* Can a probe reuse these bindings? Ignore use mode and stop at the
   shared tail of the two extensions. */
let same_entries: (t, t) => bool;
let filter_shadowed: t => t;
let filter_stepper_filter_variables: t => t;

let pp_custom_statics: (Format.formatter, custom_statics) => unit;
let pp_entry: (Format.formatter, entry) => unit;
let get_theorem_entries: t => list(theorem_entry);
