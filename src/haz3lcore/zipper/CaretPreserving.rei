type endpoint = {
  id: Language.Id.t,
  shards: option(list(int)),
};
type selection_anchor_info = {
  focus: Util.Direction.t,
  first: endpoint,
  last: endpoint,
  cursor_edge: Util.Direction.t,
};
let endpoint_of: Piece.t => endpoint;
let get_selection_anchor_info:
  (~cursor_edge: Util.Direction.t, Zipper.t) => option(selection_anchor_info);
let piece_matches: (Piece.t, endpoint) => bool;
let get_selection_edge_piece: (Util.Direction.t, Zipper.t) => option(Piece.t);
let restore_selection: (Zipper.t, selection_anchor_info) => Zipper.t;
let move_to_start: Zipper.t => Zipper.t;
let collect_predecessor_ids: Zipper.t => Language.Id.Map.t(unit);
let move_to_predecessor:
  (Zipper.t, Language.Id.Map.t(unit)) => option(Zipper.t);
let move_to_id_anc:
  (Zipper.t, (Language.Id.t, option(int), int)) => option(Zipper.t);
let move_to_id:
  (Util.Direction.t, Zipper.Caret.t, Zipper.t, Language.Id.t) =>
  option(Zipper.t);
let reposition_cursor:
  (
    Zipper.t,
    ~predecessor_ids: Language.Id.Map.t(unit),
    ~ancestor_ids: list((Language.Id.t, option(int), int)),
    ~id_init: Language.Id.t,
    ~d_init: Util.Direction.t,
    ~caret_init: Zipper.Caret.t
  ) =>
  (Zipper.t, bool);
let transform: (Zipper.t, Segment.t => Segment.t) => Zipper.t;
