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
/* Keep open forms for indentation, split at the same declarations
   as the completion pass. */
let member_lines: (~sort: Sort.t, Segment.t) => list(Segment.t);
/* The level beside a body's opening brace, shared with indentation. */
let member_level: int => int;
/* The continuation boundary of the first unfinished form on a line. */
let opening_indent: (option(int), int, Tile.t) => int;
let partition_segment:
  (
    ~use_indent_heuristic: bool=?,
    ~absorb_empty_lines: bool=?,
    ~first: int=?,
    ~ignore_indent: Util.Id.t => bool=?,
    Segment.t
  ) =>
  list((Segment.t, list(Tile.t)));
/* Whether a line that starts with the segment goes on with the partition before
   it, whose unfinished tiles these are, whatever its indentation. */
let continuation_line: (list(Tile.t), Segment.t) => bool;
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
/* Complete just the unfinished block comments, leaving code as written. */
let close_comments: (~only: Util.Id.t=?, Segment.t) => Segment.t;
let materialize_all: (~sort: Sort.t, Segment.t) => completion_result;
let materialize_one:
  (~sort: Sort.t, Segment.t, Util.Id.t) => option(completion_result);
let synthesized_shards: (list(shard_record), Tile.t, int) => bool;
type leaf =
  | LShard(Tile.t, int)
  | LPiece(Piece.t);
/* The virtual reading. Only committing a completion redeems owed spaces.
   Each reader starts empty. [on_read] sees each item read on a cache miss. */
let make_completer:
  (~on_read: Segment.t => unit=?, unit, ~sort: Sort.t, Segment.t) =>
  completion_result;
let complete_items: (~sort: Sort.t, Segment.t) => completion_result;
let derive_insertions:
  (~original: Segment.t, ~records: list(shard_record), Segment.t) =>
  list(insertion);
let for_make_term: Segment.t => completion_result;
let for_editor: Core.Memo.fn(Segment.t, completion_result);
/* Read-only. Equal pieces here need not be the current objects. */
let for_query: Segment.t => completion_result;
