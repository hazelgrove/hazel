[@deriving (show({ with_path: false }), sexp, yojson)]
type head =
  | F(Form.t)
  | ProjWrap
  | Sec;
let head: Piece.t => head;
let hosts_expression: (~host: Language.Sort.t, Segment.t) => bool;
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
/* Segment.skel(~sort) of a level's segment, reusing the level's own skeleton
   where that is the same. For tests. */
let skel_of:
  (~sort: Language.Sort.t, Segment.SecondaryCollection.level) => Skel.t;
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
    Segment.t
  ) =>
  t;
let go: Core.Memo.fn(Segment.t, t);
/* a program whose root is a module's members, parsed at that sort */
let go_mod_root_impl:
  (
    ~masks: Language.Id.Map.t(Language.IdTagged.IdTag.incomplete_mask)=?,
    Segment.t
  ) =>
  t;
module Incr: {
  type cache;
  /* Work counters and forced fallback for tests. */
  let full_analyzed: ref(int);
  /* Size of the term maps contributed by changed items, including frames. */
  let terms_added: ref(int);
  let fell_back: ref(int);
  let refuse_join: ref(option(Language.Sort.t));
  let skels_kept: ref(int);
  let go_incr:
    (
      ~root: Language.Sort.t,
      ~masks: Language.Id.Map.t(Language.IdTagged.IdTag.incomplete_mask)=?,
      ~previous: cache=?,
      Segment.t
    ) =>
    (t, option(cache));
};
/* ProgramMemo holds both the result and the item parses that can be
   reused after an edit to [previous]. */
let program:
  (
    ~root: Language.Sort.t,
    ~masks: Language.Id.Map.t(Language.IdTagged.IdTag.incomplete_mask)=?,
    ~previous: Segment.t=?,
    Segment.t
  ) =>
  t;
let syntax_data:
  (~root: Language.Sort.t, ~previous: Segment.t=?, Segment.t) =>
  (
    TermMap.t,
    TermData.t,
    Language.Id.Map.t(Piece.projector),
    list(Language.Id.t),
  );
let for_projection:
  Core.Memo.fn(
    Segment.t,
    option(Language.Grammar.any_t(Language.IdTagged.IdTag.t)),
  );
[@deriving (show({ with_path: false }), sexp, yojson)]
type completion_snapshot = {
  root: Language.Sort.t,
  source: Segment.t,
  completed: Segment.t,
};
/* the segment semantics reads: [seg] completed per item at [root], and
   its shard masks */
let semantic_segment:
  (~root: Language.Sort.t, Segment.t) =>
  (Segment.t, Language.Id.Map.t(Language.IdTagged.IdTag.incomplete_mask));
let semantic_source: Zipper.t => Segment.t;
/* The same memoized parse and completion as from_zip_for_sem_with_completion
   for a caller that already has the caret-free segment. */
let from_segment_for_sem:
  (Segment.t, ~root: Language.Sort.t) => (t, completion_snapshot);
let from_zip_for_sem_with_completion:
  (~previous: Segment.t=?, Zipper.t, ~root: Language.Sort.t) =>
  (t, completion_snapshot);
let from_zip_for_sem: (Zipper.t, ~root: Language.Sort.t) => t;
let from_source:
  (~root: Language.Sort.t, ~previous: Segment.t=?, Segment.t) =>
  (t, completion_snapshot);
