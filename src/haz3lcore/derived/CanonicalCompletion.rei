[@deriving (show({with_path: false}), sexp, yojson)]
type shard_record = {
  prefixes: list(Language.IdTagged.IdTag.shard_prefix),
  tile_id: Util.Id.t,
  original_shards: list(int),
};
let masks_of_records:
  list(shard_record) =>
  Util.Id.Map.t(Language.IdTagged.IdTag.incomplete_mask);
[@deriving (show({with_path: false}), sexp, yojson)]
type delimiter_info = {
  text: string,
  trailing_hole: option(Grout.shape),
  leading_hole: bool,
  typed_len: option(int),
  of_shard: option((Util.Id.t, int)),
};
[@deriving (show({with_path: false}), sexp, yojson)]
type insertion = {
  adjacent_id: Util.Id.t,
  side: Util.Direction.t,
  delimiters: list(delimiter_info),
};
let anchor_point: (Measured.t, insertion) => option(Util.Point.t);
[@deriving (show({with_path: false}), sexp, yojson)]
type completion_result = {
  completed_seg: Segment.t,
  shard_records: list(shard_record),
  insertions: list(insertion),
};
let coalesce_insertions: list(insertion) => list(insertion);
let leading_shards: Tile.t => list(Piece.t);
let sort_fits: (Sort.t, Sort.t) => bool;
let scan_frontier: (~start: Sort.t, list(Piece.t)) => option(int);
let operand_to_left: (Segment.t, int) => bool;
let is_prefix_witness:
  (~slot: Sort.t, ~operand_left: bool, Piece.t, Token.t) => bool;
let prefix_of_witness:
  (Piece.t, int) => option(Language.IdTagged.IdTag.shard_prefix);
let span_fits_sort: (Segment.t, Sort.t) => bool;
let clippable_sort: Sort.t => bool;
let middle_split_plan:
  Tile.t =>
  option(
    (
      int,
      Segment.t,
      Segment.t,
      option(Language.IdTagged.IdTag.shard_prefix),
    ),
  );
let complete_middle_shards: Tile.t => Tile.t;
let leading_from_incomplete: list(Tile.t) => list(Piece.t);
let skel_leftmost: Skel.t => int;
let opener_insertion_index: (Skel.t, int) => option(int);
type opener_action =
  | Splice
  | ReplaceJunction
  | ReplaceWitness(Language.IdTagged.IdTag.shard_prefix);
let opener_schedule:
  (Segment.t, ~only: option(Util.Id.t)=?, list(Tile.t)) =>
  list((int, int, Tile.t, opener_action));
let insert_openers:
  (Segment.t, ~only: option(Util.Id.t)=?, list(Tile.t)) =>
  (Segment.t, list((Util.Id.t, Language.IdTagged.IdTag.shard_prefix)));
let shard_trailing_hole: (Tile.t, int) => option(Grout.shape);
let leading_insertions:
  (Segment.t, ~only: option(Util.Id.t)=?, list(Tile.t)) => list(insertion);
let middle_insertions: list(Tile.t) => list(insertion);
let count_leading_spaces: Segment.t => int;
let continuation_line: (list(Tile.t), Segment.t) => bool;
let line_has_content: Segment.t => bool;
let partition_segment:
  (~use_indent_heuristic: bool=?, ~absorb_empty_lines: bool=?, Segment.t) =>
  list((Segment.t, list(Tile.t)));
let skel_rightmost: Skel.t => int;
let rule_chain_spans: (Segment.t, Skel.t) => list((int, int, Util.Id.t));
let splice_at_indices: (Segment.t, list((int, Piece.t))) => Segment.t;
let case_wrap_shards: Util.Id.t => (Piece.t, Piece.t);
let drop_dangling_grout: Segment.t => Segment.t;
type trailing_site =
  | TrailWitness(int)
  | TrailJunction(int);
let find_trailing_site:
  (Segment.t, ~cursor: int, Tile.t, int) => option(trailing_site);
let place_trailing_shards:
  (
    ~aggregate_anchor: option(Piece.t),
    ~content_follows: bool=?,
    Segment.t,
    list(Tile.t)
  ) =>
  (
    Segment.t,
    list(insertion),
    list((Util.Id.t, Language.IdTagged.IdTag.shard_prefix)),
  );
let verify_holes:
  (~input: Segment.t, ~completed: Segment.t, list(insertion)) =>
  list(insertion);
let complete_segment:
  (
    ~use_indent_heuristic: bool=?,
    ~only_tile: option(Util.Id.t)=?,
    Sort.t,
    Segment.t
  ) =>
  completion_result;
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
let derive_insertions:
  (~original: Segment.t, ~records: list(shard_record), Segment.t) =>
  list(insertion);
let for_make_term: Segment.t => (Segment.t, list(shard_record));
let for_editor: Core.Memo.fn(Segment.t, completion_result);
