[@deriving (show({ with_path: false }), sexp, yojson)]
type shard_record = {
  prefixes: list(Language.IdTagged.IdTag.shard_prefix),
  tile_id: Util.Id.t,
  original_shards: list(int),
};
let masks_of_records:
  list(shard_record) =>
  Util.Id.Map.t(Language.IdTagged.IdTag.incomplete_mask);
[@deriving (show({ with_path: false }), sexp, yojson)]
type delimiter_info = {
  text: string,
  trailing_hole: option(Grout.shape),
  leading_hole: bool,
  typed_len: option(int),
  of_shard: option((Util.Id.t, int)),
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type insertion = {
  adjacent_id: Util.Id.t,
  side: Util.Direction.t,
  delimiters: list(delimiter_info),
};
let anchor_point: (Measured.t, insertion) => option(Util.Point.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type completion_result = {
  completed_seg: Segment.t,
  shard_records: list(shard_record),
  insertions: list(insertion),
};
let clippable_sort: Sort.t => bool;
type opener_action =
  | Splice
  | ReplaceJunction
  | ReplaceWitness(Language.IdTagged.IdTag.shard_prefix);
/* [line]: the level of the segment's first line, when it starts mid-line */
let partition_segment:
  (
    ~use_indent_heuristic: bool=?,
    ~absorb_empty_lines: bool=?,
    ~line: option(int)=?,
    Segment.t
  ) =>
  list((Segment.t, list(Tile.t)));
/* any member level of the segment (its own, at [sort]) with an open slot
   that ends its member */
let has_open_slot:
  (~sort: Sort.t, ~follows: option(MemberLines.follows)=?, Segment.t) => bool;
type trailing_site =
  | TrailWitness(int)
  | TrailJunction(int);
/* [cut]: the segment is the rest of a level, from the middle of a line on
   that is at [line] */
let complete_segment_deep:
  (
    ~use_indent_heuristic: bool=?,
    ~only_tile: option(Util.Id.t)=?,
    ~follows: option(MemberLines.follows)=?,
    ~line: option(int)=?,
    ~cut: bool=?,
    ~sort: Sort.t,
    Segment.t
  ) =>
  completion_result;
let materialize_all: (~sort: Sort.t, Segment.t) => Segment.t;
let materialize_one:
  (~sort: Sort.t, Segment.t, Util.Id.t) => option(Segment.t);
type leaf =
  | LShard(Tile.t, int)
  | LPiece(Piece.t);
let derive_insertions:
  (~original: Segment.t, ~records: list(shard_record), Segment.t) =>
  list(insertion);
let for_make_term: Segment.t => (Segment.t, list(shard_record));
/* cumulative counts: observability for tests */
let items_completed: ref(int);
let items_by_member: ref(int);
let items_missed: ref(int);
let items_widened: ref(int);
/* the item re-molded at [sort] and regrouted, when that changes it */
let remolded: (~sort: Sort.t, Segment.t) => option(Segment.t);
let complete_item_uncached:
  (
    ~line: option(int)=?,
    ~sort: Sort.t,
    ~follows: option(MemberLines.follows)=?,
    Segment.t
  ) =>
  completion_result;
/* complete_segment_deep, per item: a complete item comes back physically
   unchanged, and an edit recompletes only its own item */
let complete_items: (~sort: Sort.t, Segment.t) => completion_result;
/* [root]: the editor's root sort. The last segment's result is kept */
let for_editor: (~root: Sort.t, Segment.t) => completion_result;
