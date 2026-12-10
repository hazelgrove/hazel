type t = ZipperBase.t;
type request = {
  left: list(Token.t),
  right: list(Token.t),
};
type repair_stats = {
  complete_multitiles: int,
  incomplete_multitiles: int,
  preserved_anchors: int,
};
let token_of_shard: Tile.t => option(Token.t);
let tokens_of_shards: list(Tile.t) => list(Token.t);
let local_missing_tokens_segment:
  (~side: Util.Direction.t, Segment.t) => list(Token.t);
let request_of_relatives: Relatives.t => option(request);
let request_is_empty: request => bool;
let request_changed: (request, request) => bool;
let consume_tokens_in_order:
  (list(Token.t), list(Token.t)) => list(Token.t);
let tokens_of_segment: Segment.t => list(Token.t);
let tokens_of_piece: Base.piece => list(Token.t);
let consume_request:
  (
    ~left_available: list(Token.t),
    ~right_available: list(Token.t),
    request
  ) =>
  request;
let consume_request_by_generation: (request, Ancestors.generation) => request;
let any_generation_consumes_request: (request, Ancestors.t) => bool;
let shard_pieces: Tile.t => list(Piece.t);
let has_incomplete_multi_deep: Piece.segment => bool;
let flatten_tiles_with_incomplete: Piece.segment => Segment.t;
let crack_siblings: Siblings.t => Siblings.t;
let explode_incomplete: Piece.segment => Segment.t;
let freshen_ancestor_shards:
  (Util.Id.t, Util.Id.Map.t((Util.Id.t, list(int))), Segment.t) =>
  (Segment.t, Util.Id.Map.t((Util.Id.t, list(int))));
let flatten_generation:
  (
    Ancestors.generation,
    Siblings.t,
    Util.Id.Map.t((Util.Id.t, list(int)))
  ) =>
  (Siblings.t, Util.Id.Map.t((Util.Id.t, list(int))));
let expand_scope:
  (
    request,
    Siblings.t,
    Ancestors.t,
    Ancestors.t,
    Util.Id.Map.t((Util.Id.t, list(int)))
  ) =>
  (
    Siblings.t,
    list(Ancestors.generation),
    Ancestors.t,
    Util.Id.Map.t((Util.Id.t, list(int))),
  );
let repair_fresh_ids:
  (Util.Id.Map.t((Util.Id.t, list(int))), Siblings.t) => Siblings.t;
let crack_rescan_repair:
  (
    ~explode: bool=?,
    ~fresh_map: Util.Id.Map.t((Util.Id.t, list(int)))=?,
    Siblings.t
  ) =>
  Siblings.t;
let collect_multitiles: Segment.t => (list(Util.Id.t), int);
let stats_of: (~anchors: Util.Id.Map.t(unit), Segment.t) => repair_stats;
let should_accept_repair: (repair_stats, repair_stats) => bool;
let accept_candidate:
  (
    ~base_scope: Relatives.t,
    ~candidate_siblings: Siblings.t,
    ~outer_ancestors: Ancestors.t,
    t
  ) =>
  t;
let siblings_have_incomplete: Siblings.t => bool;
let has_orphaned_trailing_shard: Piece.segment => bool;
let siblings_have_orphaned_trailing_shard: Siblings.t => bool;
let flatten_to_depth:
  (
    ~fresh_map: Util.Id.Map.t((Util.Id.t, list(int)))=?,
    int,
    Siblings.t,
    Ancestors.t
  ) =>
  (
    Siblings.t,
    Ancestors.t,
    Ancestors.t,
    Util.Id.Map.t((Util.Id.t, list(int))),
  );
let go_request: t => t;
let max_repair_depth: int;
let flatten_and_repair: t => t;
let go_with: (~thorough: bool, t) => t;
let go: t => t;
let go_thorough: t => t;
