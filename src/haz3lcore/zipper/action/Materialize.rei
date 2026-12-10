let rezip: (Zipper.t, Segment.t) => Zipper.t;
let prepared: Zipper.t => Segment.t;
let all: (Zipper.t, ~root: Sort.t) => Zipper.t;
let one: (Zipper.t, ~root: Sort.t, Util.Id.t) => option(Zipper.t);
