open Util;

module IdTag = IdTag;

/* A written term */
[@deriving (show({with_path: false}), sexp, yojson)]
type t('a) = Annotated.t('a, IdTag.t);

// To be used if you want to remove the id from the debug output
// let pp: ((Format.formatter, 'a) => unit, Format.formatter, t('a)) => unit =
//   (fmt_a, formatter, ta) => {
//     fmt_a(formatter, ta.term);
//   };
/* Term constructors at a stage's tag */
module Make = (W: IdTag.Stage) => {
  module Tag = IdTag.Make(W);

  /* A fresh id */
  let fresh = (term: 'a): Annotated.t('a, IdTag.tag(W.w)) => {
    term,
    annotation: Tag.fresh(),
  };

  /* The id after [prev_id] */
  let fresh_deterministic =
      (prev_id, term: 'a): Annotated.t('a, IdTag.tag(W.w)) => {
    term,
    annotation: Tag.mk_internal([Id.next(prev_id)]),
  };

  /* Given ids, for a term built rather than parsed */
  let mk_internal =
      (ids: list(Id.t), term: 'a): Annotated.t('a, IdTag.tag(W.w)) => {
    term,
    annotation: Tag.mk_internal(ids),
  };

  /* The term with a new id. The ids the stage's addition references are
     the old ones, so it is dropped; the lexeme is kept. */
  let fast_copy =
      (id, {term, annotation}: Annotated.t('a, IdTag.tag(W.w)))
      : Annotated.t('a, IdTag.tag(W.w)) => {
    term,
    annotation: {
      ...Tag.mk_internal([id]),
      lexeme: annotation.lexeme,
    },
  };
};

module Internal = Make(IdTag.InternalStage);
include Make(IdTag.WrittenStage);

/* A written term with its formatting */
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
let unwrap = (x: Annotated.t('a, 'b)) => (
  x.term,
  term' => {
    ...x,
    term: term',
  },
);
let rep_id = ({annotation: {ids, _}, _}: Annotated.t('a, IdTag.tag(_))) =>
  List.hd_exn(ids);

let ids = ({annotation: {ids, _}, _}: Annotated.t('a, IdTag.tag(_))) => ids;

/* Replace invalid temp ids with fresh ids */
let replace_temp =
    ({term, annotation}: Annotated.t('a, IdTag.tag('w)))
    : Annotated.t('a, IdTag.tag('w)) => {
  term,
  annotation: {
    ...annotation,
    ids:
      List.equal(Id.equal, annotation.ids, [Id.invalid])
        ? [Id.mk()] : annotation.ids,
  },
};

module FreshGrammar =
  Grammar.Factory({
    type t = IdTag.internal;
    let default_value = IdTag.Internal.fresh;
  });
