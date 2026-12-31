let try_transform:
  (Zipper.t, Segment.t => option(Segment.t)) => option(Zipper.t);
let transform: (Zipper.t, Segment.t => Segment.t) => Zipper.t;
let without_insertions: (list(Inserted.t), Zipper.t) => Zipper.t;
let source: Zipper.t => Zipper.t;
