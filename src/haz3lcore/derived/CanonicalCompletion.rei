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
  splice: option((Util.Id.t, option(int), Util.Direction.t)),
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
let partition_segment:
  (~use_indent_heuristic: bool=?, ~absorb_empty_lines: bool=?, Segment.t) =>
  list((Segment.t, list(Tile.t)));
type trailing_site =
  | TrailWitness(int)
  | TrailJunction(int);
let complete_segment_deep:
  (
    ~use_indent_heuristic: bool=?,
    ~only_tile: option(Util.Id.t)=?,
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
let normalize_display: Segment.t => Segment.t;
let f1_hugs_left: string => bool;
let f1_closes: string => bool;
let f1_opens: string => bool;
let rank_map: Segment.t => Stdlib.Hashtbl.t((Util.Id.t, int), int);
let finish_display:
  (
    ~marks: list((Util.Id.t, option(int))),
    ~raw: Segment.t,
    ~caret_after: option((Util.Id.t, int))=?,
    Segment.t
  ) =>
  Segment.t;
let derive_insertions:
  (~original: Segment.t, ~records: list(shard_record), Segment.t) =>
  list(insertion);
let ghost_marks: Segment.t => list((Util.Id.t, option(int)));
let splice_ghost:
  (Segment.t, ~ins: insertion, ~pieces: Segment.t) =>
  option((Segment.t, list((Util.Id.t, option(int)))));
let for_make_term: Segment.t => (Segment.t, list(shard_record));
let for_editor: Core.Memo.fn(Segment.t, completion_result);
