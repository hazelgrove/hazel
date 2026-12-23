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
  /* The module this name is another name for, by its path (`module B = A`
     and `let b = P.Inner` are); None for a module of its own, and for a
     value that is no module. A hidden type of the one is that of the other,
     so a path rooted here is read as one rooted there
     (Typ.canonical_path). The module is bound where this name is. */
  stands_for: option(TermBase.typ_t),
};

type tvar_entry = {
  /* What statics calls the variable, by the site that binds it: no other in
     scope has this name. */
  name: TyVar.t,
  /* What the term being read calls it: its binder's name there. A use in the
     term is resolved by this name ([lookup_in_term]). A program's binder has
     the name written; one in a term that elaboration made has the name
     statics gave it, or a renaming. */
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

/* What is in scope. It can only be asked about: every answer a statics
   item's check gets from its ctx is recorded while it is checked
   ([recording]), which is what tells whether the check can be reused after
   an edit. So there is no way in that does not record. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type t;

/* Entries are newest first. The use mode is absent after elaboration. */
let of_entries: (~use_mode: option(Operators.mode)=?, list(entry)) => t;
/* prepend a newest-first run of entries */
let prepend_entries: (t, list(entry)) => t;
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

/* The ctx of the builtins, which every program's starts from: having an entry
   of it says nothing of what a ctx was built from. Builtins registers it. */
let register_builtins: t => unit;

/* [retail(~from, ~onto)] maps a ctx built by extending [from] (physically:
   a ctx some analysis consed onto it) to the same ctx over [onto], and
   anything else to None. Rebuilt prefixes are shared, so mapping every ctx
   of a subtree costs the number of distinct prefix cells. */
let retail: (~from: t, ~onto: t, t) => option(t);

/* Whether two entries are the same version of the same binding: the one
   comparison that decides whether what was read has changed. */
let entry_equal: (entry, entry) => bool;

/* An entry with [f] of the type it is of, or stands for. */
let map_entry_typ: (TermBase.typ_t => TermBase.typ_t, entry) => entry;

/* What a computation read of the ctx it started from: the questions its
   own bindings did not answer, each with its answer then, "nothing"
   included. */
type reads;

/* [recording(ctx, f)] is [f()] and what it read of [ctx], whatever ctxs it
   built from it. Those are reads of the enclosing recording too. */
let recording: (t, unit => 'a) => ('a, reads);

/* A placeholder: never answered the same. */
let no_reads: reads;

/* Whether what was read is answered the same in a ctx: then the
   computation gives the same result there. */
let same_answers: (t, reads) => bool;

/* What reuses a result instead of computing it (a memo's hit, a clean
   item) has its reads, as asked in the ctx it is reused in. */
let replay: (t, reads) => unit;

/* Whether any of the answers is one of these very entries, or may be, as
   they are not all known where a whole ctx was read. */
let answered_by: (reads, list(entry)) => bool;

/* [f()] with nothing recorded. Only for what decides nothing about a
   result, as the key of a memo that replays its hits' reads. */
let untraced: (unit => 'a) => 'a;

/* [f], computed once for each ctx object it is given. */
let once_for_each: (t => 'a, t) => 'a;

/* For tests. A ctx with everything the reads do not cover replaced: each
   entry that is no answer in ctx, and bindings of the names [decoys] of
   every kind not asked about. And whether asking again tells if the
   answers changed (not after a read of the whole ctx). */
let poisoned: (t, reads, ~decoys: list(string)) => t;
let repeatable: reads => bool;
type question;
let show_question: question => string;
let questions: reads => list(question);

let use_mode: t => option(Operators.mode);
let lookup_tvar: (t, TyVar.t) => option(kind);
let lookup_tvar_id: (t, TyVar.t) => option(Id.t);
/* The kind of the type variable or alias NAME (`Type`, or an arrow kind
   for a type function). */
let lookup_tvar_typ_kind: (t, TyVar.t) => option(TypKind.t);
/* The type variable that [x], a name in the term being read, refers to: the
   innermost whose binder has that name in the term, under the name statics
   gave it. None when no binder in scope has. */
let lookup_in_term: (t, TyVar.t) => option(TyVar.t);
/* The same for the root of a path (`x` in `x.T`), which may be a value: the
   newest of either. */
let lookup_root_in_term: (t, TyVar.t) => option(TyVar.t);
let lookup_alias: (t, TyVar.t) => option(TermBase.Typ.t);
let is_alias: (t, TyVar.t) => bool;
let is_abstract: (t, TyVar.t) => bool;
let lookup_livelit: (t, string) => option(LivelitCtx.raw_livelit);
let lookup_ctr: (t, string) => option(var_entry);

/* Expressions look up written names; resolved type paths use exact names. */
let lookup_var: (t, string) => option(var_entry);
let lookup_tvar_entry: (t, TyVar.t) => option(tvar_entry);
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

/* The newest type, or type or value, written so, by the name it is bound as:
   what the name means to a reader of the program there. */
let newest_type_written: (t, string) => option(TyVar.t);
let newest_type_or_value_written: (t, string) => option(TyVar.t);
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
/* [added(ctx_after, ctx_before)]: what was bound since, newest first.
   ctx_after must extend ctx_before. */
let added: (t, t) => list(entry);
/* [scope], which extends [ctx], with the module each of these variables bound
   since stands for noted on its entry (var_entry's stands_for). */
let note_modules: (~notes: list((TyVar.t, TermBase.typ_t)), ~ctx: t, t) => t;
/* What can give a type a name, newest first: every alias, and every value that
   may be a module. */
let definitions: t => list(entry);
/* A fold over the definitions, the oldest first. [f] is given each with those
   up to it as a ctx of their own, and has to depend on nothing else: what it
   made for the definitions of one ctx is kept and gone on from for those of a
   ctx that extends it, so for every item of a program it is as much work as for
   the last. All it reads is the definitions. */
let fold_definitions: (~init: 'a, ~f: (t, 'a, entry) => 'a, t) => 'a;
let may_be_module: TermBase.typ_t => bool;
/* Everything in scope, newest first: a read of the whole ctx, so an item
   whose check does this is never reused in another. */
let entries: t => list(entry);
let filter_shadowed: t => t;
let filter_stepper_filter_variables: t => t;

let pp_custom_statics: (Format.formatter, custom_statics) => unit;
let pp_entry: (Format.formatter, entry) => unit;
