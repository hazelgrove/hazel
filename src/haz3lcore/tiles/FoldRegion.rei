type flat = {
  seg: Segment.t,
  regions: list(Base.projector),
  hosts: Id.Map.t(Base.projector),
  owner: Id.Map.t(Tile.piece),
};
let contents: Base.projector => Segment.t;
let is_open: Base.projector => bool;
let written: Segment.t => Segment.t;
let is_span: Base.projector => bool;
let not_terms: (~sort: Sort.t=?, Segment.t) => Id.Set.t;
let head: Base.projector => option(Id.t);
let flatten: Segment.t => flat;
let plain: Segment.t => Segment.t;
let as_shown: (flat, Segment.t) => Segment.t;
