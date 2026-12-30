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
       so value copies drop them. A source copy renames the tiles in
       incomplete along with the ids they describe (with_ids), since
       naively preserving them would duplicate ids one level down.
     - source- or value-meaning? lexeme is id-free and carries semantics
       into values (hole flavor, stuck unknown ops), so copies KEEP it;
       literal spellings are gated at display instead
       (ExpToSegment.Settings.use_literal_lexemes).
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
  };

  /* Constructors for IdTag.t */

  /* Create annotation with fresh id and empty secondary */
  let fresh = (): t => {
    ids: [Id.mk()],
    secondary: empty_secondary,
    incomplete: [],
    lexeme: None,
  };

  /* Create annotation with invalid id and empty secondary (for temporary terms) */
  let temp = (): t => {
    //TODO(andrew): understand why this is thunked
    ids: [Id.invalid],
    secondary: empty_secondary,
    incomplete: [],
    lexeme: None,
  };

  let is_temp = ({ ids, _ }: t): bool =>
    List.equal(Id.equal, ids, [Id.invalid]);

  /* Compute the new ids only once. A mask names one of these tiles,
     except for the application mask on a sum argument, which
     TermBase.map_sum_argument renames with the constructor. Prefixes
     name pieces of the original input, not the tile they complete. */
  let with_ids = (tag: t, ids): t => {
    let incomplete =
      switch (tag.incomplete) {
      | [] => []
      | masks =>
        let changes = List.zip_exn(tag.ids, ids);
        List.map(
          masks,
          ~f=((id, mask)) => {
            let renamed = List.Assoc.find(changes, id, ~equal=Id.equal);
            (Option.value(renamed, ~default=id), mask);
          },
        );
      };
    {
      ...tag,
      ids,
      incomplete,
    };
  };

  let for_value = (tag: t, id): t => {
    ids: [id],
    secondary: empty_secondary,
    incomplete: [],
    lexeme: tag.lexeme,
  };

  let replace_temp = (tag: t): t =>
    is_temp(tag) ? with_ids(tag, [Id.mk()]) : tag;

  /* Create annotation with specific ids and empty secondary.
     Use for internally-generated terms that don't touch surface syntax. */
  let mk_internal = (ids: list(Id.t)): t => {
    ids,
    secondary: empty_secondary,
    incomplete: [],
    lexeme: None,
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
  };

  let rep_id = ({ ids, _ }: t) => List.hd_exn(ids);

  /* The parens a hole keeps for a postfix `(…)` (`a(b)`, `A(Int)` outside a
     sum) are a node that MakeTerm makes up, so they follow the id rule at
     `derived`: an id derived from the paren tile's, distinct from the hole's
     (statics keys its info by id), printed under the paren tile's id.
     Copies replace the two ids independently. Keep the opening token on
     this synthetic node so postfix parens still differ from grouping. */
  let hole_parens = (id: Id.t): t => {
    ...mk_internal([Id.derive(~salt="hole-parens", id)]),
    lexeme: Some("("),
  };

  let is_hole_parens = (ann: t) =>
    Option.equal(String.equal, ann.lexeme, Some("("));

  /* Display-significant, id-free projection of an annotation: lexemes
     (editing an unknown operator @@ -> @@@ changes display and
     stuck-application semantics) and shard-provenance masks (typing the
     `)` of `f(5` completes the tile). Mask ids (tile id, prefix token_id,
     debris) are omitted so comparison stays id-insensitive, matching
     structural equality; aligned structure guarantees a mask cannot move
     between nodes, and the per-node mask list is compared in order. */
  [@deriving eq]
  type annotation_entry = {
    lexeme: option(string),
    /* per incomplete tile: (present shards, [(shard, len)] prefixes) */
    masks: list((list(int), list((int, int)))),
    /* a sum type written with one (ConstructorMap.has_leading_plus) */
    leading_plus: bool,
  };

  let annotation_entry_of = (~leading_plus, ann: t): annotation_entry => {
    lexeme: ann.lexeme,
    masks:
      List.map(ann.incomplete, ~f=((_, m: incomplete_mask)) =>
        (
          m.present,
          List.map(m.prefixes, ~f=(p: shard_prefix) => (p.shard, p.len)),
        )
      ),
    leading_plus,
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

let elab_ascription_salt = "elab-ascription";
let elab_ascription = (inner, term) =>
  derived(~salt=elab_ascription_salt, rep_id(inner), term);

let is_elab_ascription = (outer, inner) =>
  Id.equal(
    rep_id(outer),
    Id.derive(~salt=elab_ascription_salt, rep_id(inner)),
  );

/* A value copy, as in Exp.replace_all_ids. */
let fast_copy = (id, { term, annotation }: t('a)): t('a) => {
  incr(built);
  {
    term,
    annotation: IdTag.for_value(annotation, id),
  };
};

let ids = ({ annotation: { ids, _ }, _ }: t('a)) => ids;

let own_ids = (ids: list(Id.t)): list(Id.t) =>
  switch (ids) {
  | [id, _, ..._] when Id.is_implicit(id) => [id]
  | []
  | [_, ..._] => ids
  };

let place_of_id = (id: Id.t): option(Id.t) =>
  Option.some_if(!Id.equal(id, Id.invalid) && !Id.is_implicit(id), id);

let place = ({ annotation: { ids, _ }, _ }: t('a)): option(Id.t) =>
  switch (ids) {
  | [id, place, ..._] when Id.is_implicit(id) => place_of_id(place)
  | [id, ..._] => place_of_id(id)
  | [] => None
  };

let is_temp = ({ annotation, _ }: t('a)): bool =>
  IdTag.is_temp(annotation);

/* Replace invalid temp ids with fresh ids, preserving secondary */
let replace_temp = ({ term, annotation }: t('a)): t('a) => {
  term,
  annotation: IdTag.replace_temp(annotation),
};

/* What the nodes of a term are annotated with, in the order of a traversal:
   how many nodes there are, and those with something to compare, few in most
   terms, each with the number of nodes before it, the latest first. */
[@deriving eq]
type annotation_trace = {
  nodes: int,
  annotated: list((int, IdTag.annotation_entry)),
};

let no_annotations = {
  nodes: 0,
  annotated: [],
};

let trace_node =
    (~leading_plus, { nodes, annotated }, t: t(_)): annotation_trace => {
  nodes: nodes + 1,
  annotated:
    switch (t.annotation) {
    | { lexeme: None, incomplete: [], _ } when !leading_plus => annotated
    | annotation => [
        (nodes, IdTag.annotation_entry_of(~leading_plus, annotation)),
        ...annotated,
      ]
    },
};

let append_trace = (before, after): annotation_trace => {
  nodes: before.nodes + after.nodes,
  annotated:
    List.map(after.annotated, ~f=((n, entry)) => (before.nodes + n, entry))
    @ before.annotated,
};

/* Whether the entries of two nodes are equal, but for leading_plus, for which
   it would need their terms. Hardly any node has a lexeme or
   a mask, so this makes no entry for the others. */
let same_annotation_entry =
    ({ annotation: a, _ }: t(_), { annotation: b, _ }: t(_)): bool =>
  switch (a, b) {
  | (
      { lexeme: None, incomplete: [], _ },
      { lexeme: None, incomplete: [], _ },
    ) =>
    true
  | (
      { lexeme: Some(_) | None, incomplete: [] | [_, ..._], _ },
      { lexeme: Some(_) | None, incomplete: [] | [_, ..._], _ },
    ) =>
    IdTag.equal_annotation_entry(
      IdTag.annotation_entry_of(~leading_plus=false, a),
      IdTag.annotation_entry_of(~leading_plus=false, b),
    )
  };

/* Pair a structural equality with an in-order annotation trace check so
   lexeme-only and tile-completion-only edits invalidate caches/reuse.
   A term is asked about itself first: the walks below are as long as the
   term, and the traces build it again. */
let with_annotation_trace =
    (~trace: 'a => annotation_trace, ~eq: ('a, 'a) => bool, a: 'a, b: 'a)
    : bool =>
  phys_equal(a, b)
  || eq(a, b)
  && equal_annotation_trace(trace(a), trace(b));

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
