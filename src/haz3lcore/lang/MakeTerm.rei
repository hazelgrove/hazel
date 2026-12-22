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
/* the levels the last parse read, for skel reuse; exposed for tests */
let levels: ref(Segment.SecondaryCollection.levels);
/* Segment.skel(~sort, seg), reusing the parse's own when it read the same */
let skel_of: (~sort: Language.Sort.t, Segment.t) => Skel.t;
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
/* a Mod-rooted program, parsed whole */
let go_mod_root: Core.Memo.fn(Segment.t, t);
let for_projection:
  Core.Memo.fn(
    Segment.t,
    option(Language.Grammar.any_t(Language.IdTagged.IdTag.t)),
  );
/* the program parsed per top-level item (ItemSpans), and per member inside
   a module literal: an edit re-parses only its own item */
module Incr: {
  /* the top level's items */
  let slices: (~root: Language.Sort.t, Segment.t) => list(Segment.t);
  /* one item's (or member's) parse */
  type entry_full = {
    f_pieces: Segment.t,
    f_term: Language.Exp.t, /* Exp mode; EmptyHole placeholder in Mod mode */
    f_hole: option(Language.Id.t),
    f_mods: list(Language.Mod.t), /* Mod mode; [] in Exp mode */
    f_map: TermMap.t,
    f_td: TermData.t,
    f_proj: Language.Id.Map.t(Base.projector),
    /* its projector ids, its members' included, in go's order */
    f_plist: list(Language.Id.t),
    /* ids adopted by a term whose rep is one of the item's top pieces,
       redone against its level's frame: (id, rep, its own TermData) */
    f_adopted: list((Language.Id.t, Language.Id.t, option(TermData.data))),
    /* a member's separators, whose terms its level supplies */
    f_seps: list(Language.Id.t),
    /* a module literal: its brace, and its member level per member */
    f_kids: option((Language.Id.t, list((Language.Id.t, entry_full)))),
    /* a module literal: its member level's pieces and skel */
    f_skel: option((Segment.t, Skel.t)),
  };
  /* one per editor: the root, division and last build's entries, and the
     unions of the entries' own bindings, before fixups */
  type cache = {
    mutable c_prev:
      option(
        (
          Language.Sort.t,
          ItemSpans.ends,
          list((Language.Id.t, entry_full)),
          TermMap.t,
          TermData.t,
          Language.Id.Map.t(Base.projector),
        ),
      ),
    /* the last build's top level: its sort, pieces and skel */
    mutable c_skel: option((Language.Sort.t, Segment.t, Skel.t)),
  };
  let mk_cache: unit => cache;
  /* last whole-segment term, and the root and division it was read at */
  let last:
    ref(
      option((Language.Sort.t, ItemSpans.ends, Segment.t, Language.Exp.t)),
    );
  /* the statics path's last entries, per root */
  let term_cache:
    ref(
      option(
        (
          Language.Sort.t,
          ItemSpans.ends,
          list((Language.Id.t, entry_full)),
        ),
      ),
    );
  /* items parsed by the last term_of_root, and by go_incr cumulatively:
     observability for tests */
  let analyzed: ref(int);
  let full_analyzed: ref(int);
  /* per-item parses that gave up for a whole parse; parity tests assert 0 */
  let fell_back: ref(int);
  /* for tests: every item refuses to parse alone */
  let refuse_items: ref(bool);
  /* level skels built, and kept from the last parse: for tests */
  let skels_built: ref(int);
  let skels_kept: ref(int);
  /* Segment.skel(~sort, seg), kept from [prev] (pieces and the skel built
     from them at [sort]) when the pieces read alike */
  let reskel:
    (
      ~sort: Language.Sort.t,
      ~prev: option((Segment.t, Skel.t)),
      Segment.t
    ) =>
    Skel.t;
  /* the term alone. [ends]: the division read (ItemSpans); [shared]: an
     editor's go_incr cache, whose parses of the same pieces are reused */
  let term_of_root:
    (
      ~masks: Language.Id.Map.t(Language.IdTagged.IdTag.incomplete_mask)=?,
      ~ends: ItemSpans.ends=?,
      ~root: Language.Sort.t,
      ~shared: cache=?,
      Segment.t
    ) =>
    Language.Exp.t;
  /* [term_of_root] at Exp */
  let term_of:
    (
      ~masks: Language.Id.Map.t(Language.IdTagged.IdTag.incomplete_mask)=?,
      Segment.t
    ) =>
    Language.Exp.t;
  /* [term_of_root] at Mod */
  let term_of_mod:
    (
      ~masks: Language.Id.Map.t(Language.IdTagged.IdTag.incomplete_mask)=?,
      Segment.t
    ) =>
    Language.Exp.t;
  /* [go]'s full record, composed per item */
  let go_incr:
    (
      ~ends: ItemSpans.ends=?,
      ~root: Language.Sort.t=?,
      ~cache: cache,
      Segment.t
    ) =>
    t;
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type completion_snapshot = {
  source: Segment.t,
  completed: Segment.t,
};
/* the segment semantics reads: [seg] completed per item at [root], and
   its shard masks */
let semantic_segment:
  (~root: Language.Sort.t, Segment.t) =>
  (Segment.t, Language.Id.Map.t(Language.IdTagged.IdTag.incomplete_mask));
let semantic_source: Zipper.t => Segment.t;
/* [source] as semantics reads it: its completion, and that parsed per
   item. [shared]: an editor's parse cache */
let semantic_parse:
  (~root: Language.Sort.t, ~shared: Incr.cache=?, Segment.t) =>
  (Segment.t, Language.Exp.t);
let semantic_term:
  (~root: Language.Sort.t, ~shared: Incr.cache=?, Segment.t) => Language.Exp.t;
let from_zip_for_sem_with_completion:
  (Zipper.t, ~root: Language.Sort.t) => (t, completion_snapshot);
let from_zip_for_sem: (Zipper.t, ~root: Language.Sort.t) => t;
/* syntax data for a non-Exp-rooted editor, parsed at its own sort */
let sorted_syntax_data:
  (~root: Language.Sort.t, Segment.t) =>
  (
    TermMap.t,
    TermData.t,
    Language.Id.Map.t(Piece.projector),
    list(Language.Id.t),
  );
