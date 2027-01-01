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
     - id-bearing? secondary entries (also after_name) and incomplete masks reference ids,
       so value copies drop them and syntax copies rename mask keys;
       naively preserving them would duplicate ids one level down.
     - source- or value-meaning? lexeme is id-free and carries semantics
       into values (hole flavor, stuck unknown ops), so copies KEEP it;
       literal spellings are gated at display instead
       (ExpToSegment.Settings.use_literal_lexemes).
     A type's names (called) are of the last kind: they say what the type is
     called wherever a copy of it goes, and the ids in them name no node.
     Cache/recompute gates comparing terms must not use annotation-blind
     equality — see Equality.with_annotations and each sort's
     fast_equal_with_annotations. */
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type t = {
    [@show.opaque]
    ids: list(Id.t),
    secondary: secondary_runs,
    /* Between a name and the parentheses after it, where the two are one
       term with no node for the name, as in a derivation's L(e). */
    after_name: list(Secondary.t),
    incomplete: incomplete_tiles,
    /* Surface spelling of single-token terms whose canonical print
       differs (int/float spellings, quoted labels, explicit/LLM hole
       tokens). Printing uses it verbatim after validating it still
       matches the term's value; None for rebuilt/internal terms. */
    lexeme: option(string),
    /* Evidence from checking module paths. No runtime test or
       representation is attached to the value itself. */
    [@default Unchecked]
    checked,
    /* The names a type was written by, before they were written out, for
       showing it. Comparison and hashing do not see them. */
    [@equal (_, _) => true]
    called: names,
  }
  and checked =
    | Unchecked
    /* A selection's receiver was a path before substitution. A
       constructor needs its qualified spelling for display. In a
       type, opening a sibling can put a signature at the root. */
    | Selected
    /* An alias may still be in scope after a step that removed
       the equation with its owner. Remember that owner too. */
    | SelectedAt(Grammar.typ_t(t))
    /* A binding can export one or more values at types relative to
       another member, e.g. x : I.T. Stepping x to 1 loses that path. */
    | Exports(list((string, Grammar.typ_t(t))))
  and names =
    /* The outermost first, `U` before `T` in `type U = T`. Empty for any other
       term, and for a type that no name was given to. */
    | Names(list(called))
    /* Types by different names met, which have none in common
       (Typ.shared_names): the first two of these names, or the one whose
       arguments differ. */
    | Disagree(list(Grammar.typ_t(t)))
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
    after_name: [],
    incomplete: [],
    lexeme: None,
    checked: Unchecked,
    called: Names([]),
  };

  /* Create annotation with invalid id and empty secondary (for temporary terms) */
  let temp = (): t => {
    //TODO(andrew): understand why this is thunked
    ids: [Id.invalid],
    secondary: empty_secondary,
    after_name: [],
    incomplete: [],
    lexeme: None,
    checked: Unchecked,
    called: Names([]),
  };

  let is_temp = ({ ids, _ }: t): bool =>
    switch (ids) {
    | [id, ..._] => Id.equal(id, Id.invalid)
    | [] => false
    };

  /* The name and application tiles of a constructor have ids of
     their own, but their masks live on the surrounding sum. */
  let rename_masks = (before, after, masks: incomplete_tiles) =>
    switch (masks) {
    | [] => []
    | masks =>
      let changes =
        List.fold2_exn(
          before, after, ~init=Id.Map.empty, ~f=(changes, old_id, new_id) =>
          Id.Map.update(changes, old_id, ~f=Option.value(_, ~default=new_id))
        );
      List.map(masks, ~f=((id, mask)) =>
        (Option.value(Id.Map.find(changes, id), ~default=id), mask)
      );
    };
  let with_ids = (tag: t, ids): t => {
    ...tag,
    ids,
    incomplete: rename_masks(tag.ids, ids, tag.incomplete),
  };

  /* Replace an invalid temp id with a fresh id, preserving secondary */
  let replace_temp = (tag: t): t =>
    switch (tag.ids) {
    | [id, ...rest] when Id.equal(id, Id.invalid) =>
      let fresh = List.is_empty(rest) ? Id.mk() : Id.mk_implicit();
      with_ids(tag, [fresh, ...rest]);
    | _ => tag
    };

  /* Create annotation with specific ids and empty secondary.
     Use for internally-generated terms that don't touch surface syntax. */
  let mk_internal = (ids: list(Id.t)): t => {
    ids,
    secondary: empty_secondary,
    after_name: [],
    incomplete: [],
    lexeme: None,
    checked: Unchecked,
    called: Names([]),
  };

  /* Retain value-level metadata (lexeme, checked evidence, type names)
     on new ids while discarding surface layout (secondary, masks). */
  let copy_value = (tag: t, ids: list(Id.t)): t => {
    ...mk_internal(ids),
    lexeme: tag.lexeme,
    checked: tag.checked,
    called: tag.called,
  };

  /* Create annotation with specific ids and secondary.
     Use for terms from surface syntax where formatting should be preserved. */
  let mk =
      (
        ~incomplete: incomplete_tiles=[],
        ~lexeme: option(string)=None,
        ~after_name=[],
        ids: list(Id.t),
        secondary,
      )
      : t => {
    ids,
    secondary,
    after_name,
    incomplete,
    lexeme,
    checked: Unchecked,
    called: Names([]),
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

  /* An empty call `f()` has no argument tile of its own: derive its
     occurrence id from the `()` tile and keep `()` as its lexeme so
     copies and repeated displays keep it distinct from `f(())`. */
  let nullary_ap = (id: Id.t): t => {
    ...mk_internal([Id.derive(~salt="nullary-ap", id)]),
    lexeme: Some("()"),
  };

  let is_nullary_ap = (ann: t) =>
    Option.equal(String.equal, ann.lexeme, Some("()"));

  let selected = tag =>
    switch (tag.checked) {
    | Selected
    | SelectedAt(_) => true
    | Unchecked
    | Exports(_) => false
    };

  /* Copies of a checked binding have different occurrence ids. The
     member names and equations still have to agree for cache reuse. */
  let same_check = (a, b) =>
    phys_equal(a, b)
    || (
      switch (a, b) {
      | (SelectedAt(x), SelectedAt(y)) =>
        phys_equal(x, y) || Grammar.equal_typ_t((_, _) => true, x, y)
      | (Exports(xs), Exports(ys)) =>
        List.equal(
          ((x, t), (y, u)) =>
            String.equal(x, y)
            && (
              phys_equal(t, u) || Grammar.equal_typ_t((_, _) => true, t, u)
            ),
          xs,
          ys,
        )
      | _ => false
      }
    );

  /* All that printing reads of an annotation, without its ids: lexemes
     (editing an unknown operator @@ -> @@@ changes display and
     stuck-application semantics), shard-provenance masks (typing the
     `)` of `f(5` completes the tile), and what the ids tell but which they
     are. Leaving ids out keeps comparison id-insensitive, matching
     structural equality; the per-node mask list is compared in order.
     Not in it are the names a type was written by, though they are shown:
     these have types in them (Equality.same_annotations compares both). */
  [@deriving eq]
  type mask_entry = {
    /* which of the node's ids, and so of its tiles, the mask is for */
    tile: option(int),
    present: list(int),
    /* per typed prefix: (shard, len, whether grout is beside it) */
    prefixes: list((int, int, bool)),
  };
  [@deriving eq]
  type annotation_entry = {
    lexeme: option(string),
    /* per incomplete tile */
    masks: list(mask_entry),
    /* a sum type written with one (ConstructorMap.has_leading_plus) */
    leading_plus: bool,
    [@equal same_check]
    evidence: checked,
  };

  let annotation_entry_of = (~leading_plus, ann: t): annotation_entry => {
    lexeme: ann.lexeme,
    masks:
      List.map(ann.incomplete, ~f=((id, m: incomplete_mask)) =>
        {
          tile:
            List.findi(ann.ids, ~f=(_, id') => Id.equal(id, id'))
            |> Option.map(~f=fst),
          present: m.present,
          prefixes:
            List.map(m.prefixes, ~f=(p: shard_prefix) =>
              (p.shard, p.len, Option.is_some(p.debris))
            ),
        }
      ),
    leading_plus,
    evidence: ann.checked,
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
      ~after_name=[],
      ids: list(Id.t),
      secondary: IdTag.secondary_runs,
      term: 'a,
    )
    : t('a) => {
  term,
  annotation: IdTag.mk(~incomplete, ~lexeme, ~after_name, ids, secondary),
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
    annotation: IdTag.copy_value(annotation, [id]),
  };
};

let ids = ({ annotation: { ids, _ }, _ }: t('a)) => ids;

/* An inserted or temporary occurrence can also carry the original
   source site. A signature hole needs it even in a temporary cast. */
let has_no_tile = id => Id.is_implicit(id) || Id.equal(id, Id.invalid);

let module_name_id = Id.derive_implicit(~salt="module-name", Id.invalid);
let own_ids = (ids: list(Id.t)): list(Id.t) =>
  switch (ids) {
  | [id, _, ..._] when has_no_tile(id) => [id]
  | [id, marker] when Id.equal(marker, module_name_id) => [id]
  | []
  | [_, ..._] => ids
  };

let place_of_id = (id: Id.t): option(Id.t) =>
  Option.some_if(!has_no_tile(id), id);

let place = ({ annotation: { ids, _ }, _ }: t('a)): option(Id.t) =>
  switch (ids) {
  | [id, place, ..._] when has_no_tile(id) => place_of_id(place)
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

let checked_selection = (x: t('a)): t('a) =>
  if (IdTag.selected(x.annotation)) {
    x;
  } else {
    incr(built);
    {
      ...x,
      annotation: {
        ...x.annotation,
        checked: Selected,
      },
    };
  };

let names = (x: Grammar.typ_t(IdTag.t)): IdTag.names =>
  Grammar.written(x).annotation.called;
let called = (x: Grammar.typ_t(IdTag.t)): list(IdTag.called) =>
  switch (names(x)) {
  | Names(names) => names
  | Disagree(_) => []
  };
let with_names =
    (called: IdTag.names, x: Grammar.typ_t(IdTag.t)): Grammar.typ_t(IdTag.t) => {
  incr(built);
  let x = Grammar.written(x);
  Grammar.typ({
    ...x,
    annotation: {
      ...x.annotation,
      called,
    },
  });
};
let with_called =
    (names: list(IdTag.called))
    : (Grammar.typ_t(IdTag.t) => Grammar.typ_t(IdTag.t)) =>
  with_names(Names(names));

type annotation_entry = IdTag.annotation_entry;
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
    | { lexeme: None, incomplete: [], checked: Unchecked, _ }
        when !leading_plus => annotated
    | annotation => [
        (nodes, IdTag.annotation_entry_of(~leading_plus, annotation)),
        ...annotated,
      ]
    },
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
    IdTag.same_check(a.checked, b.checked)

  | (
      { lexeme: Some(_) | None, incomplete: [] | [_, ..._], _ },
      { lexeme: Some(_) | None, incomplete: [] | [_, ..._], _ },
    ) =>
    IdTag.equal_annotation_entry(
      IdTag.annotation_entry_of(~leading_plus=false, a),
      IdTag.annotation_entry_of(~leading_plus=false, b),
    )
  };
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
