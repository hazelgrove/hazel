open Util;

module IdTag = {
  /* Secondary runs stored as (before, after) pairs.
     - before: secondary immediately before this term (after preceding delimiter or sibling)
     - after: secondary immediately after this term (before following delimiter or sibling) */
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type secondary_runs = (list(Secondary.t), list(Secondary.t));

  let empty_secondary: secondary_runs = ([], []);

  /* A partially-typed shard: the user's token witnesses the first
     `len` chars of the shard's text (`i` for `in`); token_id is the
     original token piece's id so printing reconstructs that exact
     piece (roundtrip). */
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type shard_prefix = {
    shard: int,
    len: int,
    token_id: Id.t,
    /* concave junction grout adjacent to the witness token in the
       buffer (leading witnesses sit in operand position, so their
       brokenness leaves real grout): recorded so the reprint
       reproduces the buffer's layout exactly */
    debris: option(Id.t),
  };

  /* Shard provenance for canonical completion: for each tile of this term
     that was completed, the shard indices physically present in the visible
     segment (missing shards were synthesized). Empty for fully-typed terms.
     Printing emits only the listed shards; see ExpToSegment. */
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type incomplete_mask = {
    present: list(int),
    prefixes: list(shard_prefix),
  };

  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type incomplete_tiles = list((Id.t, incomplete_mask));

  /* Copy semantics: every field must declare what happens under the
     copy/re-id operations (fast_copy, Exp.replace_all_ids, replace_temp).
     Two axes decide it:
     - id-bearing? secondary entries and incomplete masks reference ids,
       so value copies must DROP them (or remap, which nothing needs yet);
       naively preserving them would duplicate ids one level down.
     - source- or value-meaning? lexeme is id-free and carries semantics
       into values (hole flavor, stuck unknown ops), so copies KEEP it;
       literal spellings are gated at display instead
       (ExpToSegment.Settings.use_literal_lexemes).
     A type's names (names) are of the last kind: they say what the type is
     called wherever a copy of it goes, and the ids in them name no node.
     Cache/recompute gates comparing terms must not use annotation-blind
     equality — see Equality.with_annotations and each sort's
     fast_equal_with_annotations. */
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type t = {
    [@show.opaque]
    ids: list(Id.t),
    secondary: secondary_runs,
    incomplete: incomplete_tiles,
    /* Surface spelling of single-token terms whose canonical print
       differs (int/float spellings, quoted labels, explicit/LLM hole
       tokens). Printing uses it verbatim after validating it still
       matches the term's value; None for rebuilt/internal terms. */
    lexeme: option(string),
    /* The names a type was written by, before they were written out, for
       showing it (Naming); the outermost first, `U` before `T` in
       `type U = T`. Unnamed for any other term. No part of what the type is:
       comparison and hashing do not see it. */
    [@equal (_, _) => true]
    names,
  }
  and names =
    | Unnamed
    | Named(list(called))
    /* Remembered on the type, as types meet two at a time: `Point` beside
       `Vector` has no name, and so has that beside another `Point`. */
    | Disagree(disagreement)
  and disagreement = {
    among: list(called),
    shared: list(called),
  }
  /* A name (`T`, `M.T`), which says by the binding it refers to where it is
     from (TyVar), and what it was applied to: `Tag(Int)` has one argument,
     `R(a, b)(c)` two, the first of them a pair. */
  and called = {
    name: Grammar.typ_t(t),
    args: list(Grammar.typ_t(t)),
  };

  /* Constructors for IdTag.t */

  /* Create annotation with fresh id and empty secondary */
  let fresh = (): t => {
    ids: [Id.mk()],
    secondary: empty_secondary,
    incomplete: [],
    lexeme: None,
    names: Unnamed,
  };

  /* Create annotation with invalid id and empty secondary (for temporary terms) */
  let temp = (): t => {
    //TODO(andrew): understand why this is thunked
    ids: [Id.invalid],
    secondary: empty_secondary,
    incomplete: [],
    lexeme: None,
    names: Unnamed,
  };

  /* Replace an invalid temp id with a fresh id, preserving secondary */
  let replace_temp = (tag: t): t => {
    ...tag,
    ids: List.equal(Id.equal, tag.ids, [Id.invalid]) ? [Id.mk()] : tag.ids,
  };

  /* Create annotation with specific ids and empty secondary.
     Use for internally-generated terms that don't touch surface syntax. */
  let mk_internal = (ids: list(Id.t)): t => {
    ids,
    secondary: empty_secondary,
    incomplete: [],
    lexeme: None,
    names: Unnamed,
  };

  /* Create annotation with specific ids and secondary.
     Use for terms from surface syntax where formatting should be preserved. */
  let mk =
      (
        ~incomplete: incomplete_tiles=[],
        ~lexeme: option(string)=None,
        ids: list(Id.t),
        secondary,
      )
      : t => {
    ids,
    secondary,
    incomplete,
    lexeme,
    names: Unnamed,
  };

  let rep_id = ({ ids, _ }: t) => List.hd_exn(ids);

  let names_equal_by =
      (same: (called, called) => bool, a: names, b: names): bool =>
    phys_equal(a, b)
    || (
      switch (a, b) {
      | (Unnamed, Unnamed) => true
      | (Named(a), Named(b)) => List.equal(same, a, b)
      | (Disagree(a), Disagree(b)) =>
        List.equal(same, a.among, b.among)
        && List.equal(same, a.shared, b.shared)
      | (Unnamed | Named(_) | Disagree(_), _) => false
      }
    );

  /* Display-significant, id-free projection of an annotation: lexemes
     (editing an unknown operator @@ -> @@@ changes display and
     stuck-application semantics) and shard-provenance masks (typing the
     `)` of `f(5` completes the tile). Mask ids (tile id, prefix token_id,
     debris) are omitted so comparison stays id-insensitive, matching
     structural equality; aligned structure guarantees a mask cannot move
     between nodes, and the per-node mask list is compared in order.
     Of a type also the names it was written by: `Age` and `Size` are shown,
     though both are `Int`. */
  let rec equal_names = (a: names, b: names): bool =>
    names_equal_by(
      (a, b) =>
        equal_with_names(a.name, b.name)
        && List.equal(equal_with_names, a.args, b.args),
      a,
      b,
    )
  and equal_with_names = (a: Grammar.typ_t(t), b: Grammar.typ_t(t)): bool =>
    phys_equal(a, b)
    || Grammar.equal_typ_t((a, b) => equal_names(a.names, b.names), a, b);

  [@deriving eq]
  type annotation_entry = {
    [@equal equal_names]
    names,
    lexeme: option(string),
    /* per incomplete tile: (present shards, [(shard, len)] prefixes) */
    masks: list((list(int), list((int, int)))),
  };

  let annotation_entry_of = (ann: t): annotation_entry => {
    names: ann.names,
    lexeme: ann.lexeme,
    masks:
      List.map(ann.incomplete, ~f=((_, m: incomplete_mask)) =>
        (
          m.present,
          List.map(m.prefixes, ~f=(p: shard_prefix) => (p.shard, p.len)),
        )
      ),
  };
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type t('a) = Annotated.t('a, IdTag.t);

// To be used if you want to remove the id from the debug output
// let pp: ((Format.formatter, 'a) => unit, Format.formatter, t('a)) => unit =
//   (fmt_a, formatter, ta) => {
//     fmt_a(formatter, ta.term);
//   };
/* Constructors for t('a) - wrapped terms */

/* Nodes built: each term made fresh, copied or rewrapped here counts one,
   as does each node built with a `FreshGrammar` constructor (below) and
   each node a TermBase `map_term` rebuilds. That includes the
   re-id pass `Exp.replace_all_ids` (the final result in `Evaluator.finish`,
   and each variable `Substitution.in_exp` substitutes), which walks with
   `map_term`. Read around an evaluation (Test_PerfBudgets) it is the nodes
   that evaluation built: deterministic, as its steps are, and it sees what
   a step count does not, a step that copies a whole value (an ascription
   pushed through a list, before #2679).

   Not counted: `mk`, `replace_temp` and `derived` (statics builds its
   elaboration casts with `derived`, in StaticsBase.cast_unless_equal:
   before an evaluation, so outside what the budgets read around it).
   Nor is a node built by hand,
   as a record literal `{term, annotation}` or `{...x, term}` outside this
   file: a copy written that way is invisible to the budgets, so build terms
   with the constructors here. The count is global: read it around one
   evaluation at a time, not across interleaved ones. */
let built = ref(0);

/* Create term with fresh id and empty secondary */
let fresh = (term: 'a): t('a) => {
  incr(built);
  {
    term,
    annotation: IdTag.fresh(),
  };
};

/* Create term with deterministic next id and empty secondary */
let fresh_deterministic = (prev_id, term): t('a) => {
  incr(built);
  {
    term,
    annotation: IdTag.mk_internal([Id.next(prev_id)]),
  };
};

/* Create a term whose id is derived from `base` under `salt`, for syntax
   that statics generates: unlike a fresh id, it is the same on every run.
   Distinct salts give independent ids from one base. */
let derived = (~salt: string, base: Id.t, term: 'a): t('a) => {
  term,
  annotation: IdTag.mk_internal([Id.derive(~salt, base)]),
};

/* Create term with specific ids and empty secondary.
   Use for internally-generated terms that don't touch surface syntax. */
let mk_internal = (ids: list(Id.t), term: 'a): t('a) => {
  incr(built);
  {
    term,
    annotation: IdTag.mk_internal(ids),
  };
};

/* Create term with specific ids and secondary.
   Use for terms from surface syntax where formatting should be preserved. */
let mk =
    (
      ~incomplete: IdTag.incomplete_tiles=[],
      ~lexeme: option(string)=None,
      ids: list(Id.t),
      secondary: IdTag.secondary_runs,
      term: 'a,
    )
    : t('a) => {
  term,
  annotation: IdTag.mk(~incomplete, ~lexeme, ids, secondary),
};

let term_of = (x: Annotated.t('a, 'b)) => x.term;
let unwrap = (x: t('a)) => (
  x.term,
  term' => {
    incr(built);
    {
      ...x,
      term: term',
    };
  },
);
let rep_id = ({ annotation: { ids, _ }, _ }: Annotated.t('a, IdTag.t)) =>
  List.hd_exn(ids);

/* Copy term with a new id, discarding secondary.
   Note: This discards secondary (formatting) information. If preserving
   formatting through evaluation becomes important, this would need to
   accept a source term and copy its secondary, or we'd need a variant
   like fast_copy_with_secondary(id, source, term).
   Also discards shard provenance: the new ids no longer reference the
   original tiles. */
let fast_copy = (id, { term, annotation }: t('a)): t('a) => {
  incr(built);
  {
    term,
    annotation: {
      ids: [id],
      secondary: IdTag.empty_secondary,
      incomplete: [],
      lexeme: annotation.lexeme,
      names: annotation.names,
    },
  };
};

let ids = ({ annotation: { ids, _ }, _ }: t('a)) => ids;

/* Replace invalid temp ids with fresh ids, preserving secondary */
let replace_temp = ({ term, annotation }: t('a)): t('a) => {
  term,
  annotation: IdTag.replace_temp(annotation),
};

let names = (x: t('a)): IdTag.names => x.annotation.names;
let with_names = (names: IdTag.names, x: t('a)): t('a) => {
  incr(built);
  {
    ...x,
    annotation: {
      ...x.annotation,
      names,
    },
  };
};
let called_of = (names: IdTag.names): list(IdTag.called) =>
  switch (names) {
  | Unnamed => []
  | Named(called)
  | Disagree({ shared: called, _ }) => called
  };
let called = (x: t('a)): list(IdTag.called) =>
  called_of(x.annotation.names);
let named = (called: list(IdTag.called)): IdTag.names =>
  switch (called) {
  | [] => Unnamed
  | [_, ..._] => Named(called)
  };

let named_within = (~outer: IdTag.names, inner: IdTag.names): IdTag.names =>
  switch (outer, inner) {
  | (Unnamed, names)
  | (names, Unnamed) => names
  /* It has a name again since the others disagreed. */
  | (Named(outer), Named(inner) | Disagree({ shared: inner, _ })) =>
    Named(outer @ inner)
  | (
      Disagree({ among, shared }),
      Named(inner) | Disagree({ shared: inner, _ }),
    ) =>
    Disagree({
      among,
      shared: shared @ inner,
    })
  };

let map_args = (f, names: IdTag.names): IdTag.names => {
  let each =
    List.map(~f=({ name, args }: IdTag.called) =>
      (
        {
          name,
          args: List.map(args, ~f),
        }: IdTag.called
      )
    );
  switch (names) {
  | Unnamed => Unnamed
  | Named(called) => Named(each(called))
  | Disagree({ among, shared }) =>
    Disagree({
      among: each(among),
      shared: each(shared),
    })
  };
};
let args_of_names = (x: t('a)) => {
  let args = List.concat_map(~f=({ args, _ }: IdTag.called) => args);
  switch (x.annotation.names) {
  | Unnamed => []
  | Named(called) => args(called)
  | Disagree({ among, shared }) => args(among) @ args(shared)
  };
};

type annotation_entry = IdTag.annotation_entry;

let annotation_entry_of = (t: t(_)): annotation_entry =>
  IdTag.annotation_entry_of(t.annotation);

/* Pair a structural equality with an in-order annotation trace check so
   lexeme-only and tile-completion-only edits invalidate caches/reuse. */
let with_annotation_trace =
    (
      ~trace: 'a => list(annotation_entry),
      ~eq: ('a, 'a) => bool,
      a: 'a,
      b: 'a,
    )
    : bool =>
  eq(a, b) && List.equal(IdTag.equal_annotation_entry, trace(a), trace(b));

module FreshGrammar =
  Grammar.Factory({
    type t = IdTag.t;
    /* Each Grammar.Factory constructor asks for this once (whether or not
       it was handed an annotation), so this counts one for each node built
       through FreshGrammar: the evaluator's steps (Transition), Ascriptions
       and the builtins build their terms this way. */
    let default_value = (): IdTag.t => {
      incr(built);
      IdTag.fresh();
    };
  });
