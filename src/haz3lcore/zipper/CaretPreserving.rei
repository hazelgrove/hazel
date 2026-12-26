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
let try_transform:
  (Zipper.t, Segment.t => option(Segment.t)) => option(Zipper.t);
let transform: (Zipper.t, Segment.t => Segment.t) => Zipper.t;
