[@deriving (show({ with_path: false }), sexp, yojson)]
type head =
  | F(Form.t)
  | ProjWrap
  | Sec;
let head: Piece.t => head;
[@deriving (show({ with_path: false }), sexp, yojson)]
type tile = (Language.Id.t, (head, list(Language.Any.t)));
[@deriving (show({ with_path: false }), sexp, yojson)]
type tiles = Util.Aba.t(tile, Language.Any.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type unsorted =
  | Op(tiles)
  | Pre(tiles, Language.Any.t)
  | Post(Language.Any.t, tiles)
  | Bin(Language.Any.t, tiles, Language.Any.t);
type t = {
  term: Language.Exp.t,
  last_expression: option(Language.Id.t),
  terms: TermMap.t,
  term_data: TermData.t,
  projectors: Language.Id.Map.t(Piece.projector),
  projector_list: list(Language.Id.t),
};
let ids: unsorted => list(Language.Id.t);
/* A bare call head the printer must protect in an ordinary application. */
let drv_special_call:
  Language.Drv.Exp.term => option(Language.Drv.Exp.t => Language.Drv.Exp.term);
/* Segment.skel(~sort) of a level's segment, reusing the level's own skeleton
   where that is the same. For tests. */
let skel_of:
  (~sort: Language.Sort.t, Segment.SecondaryCollection.level) => Skel.t;
let return:
  (
    Language.IdTagged.t('a) => Language.Any.t,
    ~lexeme: option(string)=?,
    list(Id.t),
    ~mask_ids: list(Id.t)=?,
    'a
  ) =>
  Language.IdTagged.t('a);
let parse_sum_term:
  Language.Typ.t => Language.ConstructorMap.variant(Language.Typ.t);
let exp: unsorted => Language.Grammar.exp_t(Language.IdTagged.IdTag.t);
let exp_term: unsorted => (Language.Exp.term, list(Language.Id.t));
let pat: unsorted => Language.Grammar.pat_t(Language.IdTagged.IdTag.t);
let pat_term: unsorted => (Language.Pat.term, list(Language.Id.t));
let unsorted: (Language.Sort.t, Skel.t, Segment.t) => unsorted;
let go_impl:
  (
    ~keep_secondary: bool=?,
    ~masks: Language.Id.Map.t(Language.IdTagged.IdTag.incomplete_mask)=?,
    Segment.t
  ) =>
  t;
let go: Core.Memo.fn(Segment.t, t);
let for_syntax: Core.Memo.fn(Segment.t, t);
/* The previous display supplies candidates. Only the segment determines the answer. */
let after: (TermData.t, Segment.t) => t;
let for_projection:
  Core.Memo.fn(
    Segment.t,
    option(Language.Grammar.any_t(Language.IdTagged.IdTag.t)),
  );
[@deriving (show({ with_path: false }), sexp, yojson)]
type completion_snapshot = {
  source: Segment.t,
  completed: Segment.t,
};
let semantic_source: Zipper.t => Segment.t;
/* The same parse together with which delimiters are actually written.
   Unlike the snapshot, the masks stay local to the editor. */
let from_segment_for_sem:
  Segment.t =>
  (
    (t, completion_snapshot),
    Language.Id.Map.t(Language.IdTagged.IdTag.incomplete_mask),
  );
let from_zip_for_sem_with_completion:
  (Zipper.t, ~root: Language.Sort.t) => (t, completion_snapshot);
let from_zip_for_sem: (Zipper.t, ~root: Language.Sort.t) => t;

/* Hash used by the semantic zipper memo, exposed for its laws. */
let zipper_hash: Zipper.t => int;

/* Parse a form at its declared sort for coverage tests. */
let parse_at: (Language.Sort.t, Segment.t) => (Language.Any.t, TermMap.t);
