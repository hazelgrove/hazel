let unfold_all: Segment.t => (Segment.t, list((Id.t, Id.t)));
let fold_region: (~sort: Sort.t, Segment.t) => option(Tile.piece);
type span = {
  before: Segment.t,
  run: Segment.t,
  after: Segment.t,
  sort: Sort.t,
};
type folded = {
  zipper: ZipperBase.t,
  fold: Id.t,
  moved: list((Id.t, Id.t)),
};
let fold_selection: ZipperBase.t => option(folded);
