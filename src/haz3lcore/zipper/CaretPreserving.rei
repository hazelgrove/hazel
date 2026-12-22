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
let transform: (Zipper.t, Segment.t => Segment.t) => Zipper.t;
