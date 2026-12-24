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
type saved = {
  id_init: Language.Id.t,
  d_init: Util.Direction.t,
  caret_init: ZipperBase.caret,
  predecessor_ids: Language.Id.Map.t(unit),
  ancestor_ids: list((Language.Id.t, option(int), int)),
  selection: option(selection_anchor_info),
};
/* For the test's slow version of transform. */
let save_cursor: Zipper.t => saved;
let piece_matches: (Piece.t, endpoint) => bool;
let transform: (Zipper.t, Segment.t => Segment.t) => Zipper.t;
