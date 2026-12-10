let snapshot: (~enabled: bool, Zipper.t) => option(Id.Map.t(unit));
type child_plan =
  | Fix
  | Shift(int)
  | Leave;
let snapshot_pieces: (~enabled: bool, Zipper.t) => option(Id.Map.t(unit));
let go_region:
  (~before_pieces: option(Id.Map.t(unit)), Zipper.t) => Zipper.t;
let go: (~before: option(Id.Map.t(unit)), Zipper.t) => Zipper.t;
let around:
  (~enabled: bool, Zipper.t, Zipper.t => option(Zipper.t)) =>
  option(Zipper.t);
let around_res:
  (~enabled: bool, Zipper.t, Zipper.t => Core.result(Zipper.t, 'e)) =>
  Core.result(Zipper.t, 'e);
