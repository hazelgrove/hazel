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
  terms: TermMap.t,
  term_data: TermData.t,
  projectors: Language.Id.Map.t(Piece.projector),
  projector_list: list(Language.Id.t),
};
let ids: unsorted => list(Language.Id.t);
let map: ref(TermMap.t);
let return:
  (
    Language.IdTagged.t('a) => Language.Any.t,
    ~lexeme: option(string)=?,
    list(Id.t),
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
    ~masks: Language.Id.Map.t(Language.IdTagged.IdTag.incomplete_mask)=?,
    ~keep_secondary: bool=?,
    Segment.t
  ) =>
  t;
/* The term keeps the source's whitespace and comments, for printing it back
   as written. */
let go: Core.Memo.fn(Segment.t, t);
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
/* The program's meaning, for statics and evaluation: the term has no
   whitespace or comments. */
let from_zip_for_sem_with_completion:
  (Zipper.t, ~root: Language.Sort.t) => (t, completion_snapshot);
let from_zip_for_sem: (Zipper.t, ~root: Language.Sort.t) => t;
