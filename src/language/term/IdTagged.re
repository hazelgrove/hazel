open Util;

[@deriving (show({with_path: false}), sexp, yojson)]
type t('a) = Annotated.t('a, IdTag.t);

// To be used if you want to remove the id from the debug output
// let pp: ((Format.formatter, 'a) => unit, Format.formatter, t('a)) => unit =
//   (fmt_a, formatter, ta) => {
//     fmt_a(formatter, ta.term);
//   };
/* Constructors for t('a) - wrapped terms */

/* Create term with fresh id and empty secondary */
let fresh = (term: 'a): t('a) => {
  term,
  annotation: IdTag.fresh(),
};

/* Create term with deterministic next id and empty secondary */
let fresh_deterministic = (prev_id, term): t('a) => {
  term,
  annotation: IdTag.mk_internal([Id.next(prev_id)]),
};

/* Create term with specific ids and empty secondary.
   Use for internally-generated terms that don't touch surface syntax. */
let mk_internal = (ids: list(Id.t), term: 'a): t('a) => {
  term,
  annotation: IdTag.mk_internal(ids),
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
    ...x,
    term: term',
  },
);
let rep_id = ({annotation: {ids, _}, _}: Annotated.t('a, IdTag.t)) =>
  List.hd_exn(ids);

/* Copy term with a new id, discarding secondary.
   Note: This discards secondary (formatting) information. If preserving
   formatting through evaluation becomes important, this would need to
   accept a source term and copy its secondary, or we'd need a variant
   like fast_copy_with_secondary(id, source, term).
   Also discards shard provenance: the new ids no longer reference the
   original tiles. */
let fast_copy = (id, {term, annotation}: t('a)): t('a) => {
  term,
  annotation: {
    ids: [id],
    secondary: IdTag.empty_secondary,
    incomplete: [],
    lexeme: annotation.lexeme,
  },
};

let ids = ({annotation: {ids, _}, _}: t('a)) => ids;

/* Replace invalid temp ids with fresh ids, preserving secondary */
let replace_temp =
    ({term, annotation: {ids, secondary, incomplete, lexeme}}: t('a))
    : t('a) => {
  term,
  annotation: {
    ids: List.equal(Id.equal, ids, [Id.invalid]) ? [Id.mk()] : ids,
    secondary,
    incomplete,
    lexeme,
  },
};

module FreshGrammar =
  TermBase.Factory({
    let default_value = (): IdTag.t => IdTag.fresh();
  });
