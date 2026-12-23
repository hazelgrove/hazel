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
let extend_alias: (t, TyVar.t, Id.t, TermBase.Typ.t) => t;
let add_ctrs: (t, TyVar.t, TermBase.Typ.sum_map) => t;
let set_use_mode: (t, option(Operators.mode)) => t;

/* Index the builtin entries, the tail every statics ctx ends in, so a
   lookup that reaches them answers in constant time. Builtins calls this
   once, on the list it never changes afterwards; a lookup recognizes the
   tail by physical equality. */
let index_tail: list(entry) => unit;

/* Whether lookups in a ctx reach the indexed tail (for tests). */
let ends_in_indexed_tail: t => bool;

/* [retail(~from, ~onto)] maps a ctx built by extending [from] (physically:
   a ctx some analysis consed onto it) to the same ctx over [onto], and
   anything else to None. Rebuilt prefixes are shared, so mapping every ctx
   of a subtree costs the number of distinct prefix cells. */
let retail: (~from: t, ~onto: t, t) => option(t);

/* Whether two entries are the same version of the same binding: the one
   comparison that decides whether what was read has changed. */
let entry_equal: (entry, entry) => bool;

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

/* Whether any of the answers is one of these very entries. */
let answered_by: (reads, list(entry)) => bool;

/* [f()] with nothing recorded. Only for what decides nothing about a
   result, as the key of a memo that replays its hits' reads. */
let untraced: (unit => 'a) => 'a;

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

/* What a type variable, or a path's root, refers to where ctx is in scope:
   as written, the newest binding of its name; else itself. */
let lookup_written: (t, TyVar.t) => option(TyVar.t);
let lookup_root: (t, TyVar.t) => option(TyVar.t);

/* The next level for opening a type binder in this context. */
let open_level: t => int;
let get_id: entry => Id.t;
let get_var_entries: t => list(var_entry);
let binding_of: (t, Var.t) => Binding.t;
let is_base_typ: TyVar.t => bool;

/* Remove as many oldest entries as prefix_ctx contains; no prefix check. */
let subtract_prefix: (t, t) => option(t);
/* [added(ctx_after, ctx_before)]: what was bound since, newest first.
   ctx_after must extend ctx_before. */
let added: (t, t) => list(entry);
/* Everything in scope, newest first: a read of the whole ctx, so an item
   whose check does this is never reused in another. */
let entries: t => list(entry);
let filter_shadowed: t => t;
let filter_stepper_filter_variables: t => t;

let pp_custom_statics: (Format.formatter, custom_statics) => unit;
let pp_entry: (Format.formatter, entry) => unit;
