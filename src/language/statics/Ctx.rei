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

/* What is in scope at a place. It is abstract, so that it can only be asked
   about, through the functions below: whoever wants to know what a computation
   depended on (to run it again only when that changes) will have to record
   nothing but their answers. So a new function should ask for as little as its
   callers need, and one that goes through every entry belongs with those marked
   as reading everything.

   Statics.mk remembers its answers by the whole ctx, under polymorphic compare
   and hash, which no function here sees. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type t;

/* --- Making a ctx: these ask nothing --- */

let empty: t;
let empty_pre_elaboration: t;
let empty_post_elaboration: t;
/* The ctx of these entries, the newest first. */
let of_entries: (~use_mode: option(Operators.mode)=?, list(entry)) => t;
let extend: (t, entry) => t;
let extend_tvar: (t, tvar_entry) => t;
let extend_alias:
  (t, TyVar.t, Util.Id.t, ~typ_kind: TypKind.t=?, TermBase.Typ.t) => t;
/* ctx extended with the constructors of alias NAME, whose parameters (one
   list per curried group) quantify each constructor's schema. */
let add_ctrs_with_params:
  (t, TyVar.t, list(list(TermBase.TPat.t)), TermBase.Typ.sum_map) => t;
let set_use_mode: (t, option(Operators.mode)) => t;

/* --- Questions about one name, or the mode --- */

/* What `use` says of literals and operators. None once elaborated. */
let use_mode: t => option(Operators.mode);

let lookup_var: (t, string) => option(var_entry);
let binding_of: (t, Var.t) => Binding.t;
let lookup_ctr: (t, string) => option(var_entry);
/* Every constructor entry named NAME, innermost first, for callers that
   disambiguate same-named constructors by the analysis type. */
let lookup_ctrs: (t, string) => list(var_entry);
let newest_var_or_ctr:
  (t, string) =>
  option(
    [
      | `Ctr(var_entry)
      | `Var(var_entry)
    ],
  );
let lookup_livelit: (t, string) => option(LivelitCtx.raw_livelit);

let lookup_tvar: (t, TyVar.t) => option(kind);
let lookup_tvar_id: (t, TyVar.t) => option(Util.Id.t);
/* The kind of the type variable or alias NAME (`Type`, or an arrow kind
   for a type function). */
let lookup_tvar_typ_kind: (t, TyVar.t) => option(TypKind.t);
let lookup_alias: (t, TyVar.t) => option(TermBase.Typ.t);
let is_alias: (t, TyVar.t) => bool;
let is_abstract: (t, TyVar.t) => bool;
/* The type variable that [x], a name in the term being read, refers to: the
   innermost whose binder has that very name in the term, under the name
   statics gave it. None when no binder in scope has. */
let lookup_in_term: (t, TyVar.t) => option(TyVar.t);
/* The innermost type variable that is written so, under the name statics gave
   it: what the written name means to a reader of the program there. */
let newest_type_written: (t, string) => option(TyVar.t);

/* --- Questions about every alias --- */

/* Whether F holds of what some alias is defined as, shadowed ones included. */
let exists_alias: (t, ~f: TermBase.typ_t => bool) => bool;

/* --- Questions about what was bound between two places ---
   Of what is outside both, they ask nothing. */

/* [var_bound_since(~before, after)] is whether a variable of a name was bound
   between BEFORE and AFTER, which is BEFORE plus some new bindings. Give it the
   two ctxs once to ask about many names. */
let var_bound_since: (~before: t, t, string) => bool;
/* The same for a type variable or alias. */
let type_bound_since: (~before: t, t, TyVar.t) => bool;
/* Whether two ctxs that extend one ctx did so by equal entries. It goes no
   further than the entries they share. */
let same_entries: (t, t) => bool;
/* [retail(~from, ~onto)] maps a ctx that extends FROM (physically: a ctx some
   analysis consed onto its entries) to ONTO extended by the same entries, and
   anything else to None. It is for repairing every ctx of an analyzed subtree
   at once, so the rebuilt ctxs are memoized and shared: mapping them all
   costs the number of distinct prefix cells, not the sum of their lengths. */
let retail: (~from: t, ~onto: t, t) => option(t);

/* --- READING EVERYTHING ---
   The answers of these depend on every entry, so whatever calls one depends on
   all that is in scope. They are for what shows, lists or writes a whole ctx
   (as show, sexp_of_t and yojson_of_t do), and not for statics, but for the
   uses that say why. */

/* Everything in scope, the newest first. */
let entries: t => list(entry);
let get_var_entries: t => list(var_entry);
let filter_shadowed: t => t;
let filter_stepper_filter_variables: t => t;
/* The ctx without as many of its oldest entries as the second one has. */
let subtract_prefix: (t, t) => option(t);
/* ctx with the types F gives in place of its entries' types (an alias's being
   its definition), or None to keep one. F goes from the newest entry to the
   oldest, passing on what it accumulates. Statics needs it where a type
   variable cannot be renamed apart (Typ.extend_tvar). */
let retype:
  (t, ~init: 'acc, ~f: ('acc, entry) => ('acc, option(TermBase.typ_t))) => t;

/* --- Not about a ctx --- */

let get_id: entry => Util.Id.t;
/* The leftmost alias name of a constructor's result type, through
   `poly`, arrow results, type applications and parentheses. */
let result_head_name_of: TermBase.Typ.t => option(TyVar.t);
let is_base_typ: TyVar.t => bool;
