let buffer_clear: Zipper.t => Zipper.t;
let set_tydi_buffer:
  (~root: Sort.t, ~seg: Segment.t=?, option(Language.Info.t), Zipper.t) =>
  Zipper.t;
let go:
  (
    ~root: Sort.t,
    ~seg: Segment.t=?,
    ~ci: option(Language.Info.t),
    Action.buffer,
    Zipper.t
  ) =>
  Util.Result.t(Zipper.t, Action.Failure.t);
