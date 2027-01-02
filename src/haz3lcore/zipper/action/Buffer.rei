let buffer_clear: Zipper.t => Zipper.t;
let buffer_accept:
  (~ci: option(Language.Info.t), Zipper.t, ~root: Sort.t) => option(Zipper.t);
let set_tydi_buffer: (option(Language.Info.t), Zipper.t) => Zipper.t;
let go:
  (~ci: option(Language.Info.t), Action.buffer, Zipper.t, ~root: Sort.t) =>
  Util.Result.t(Zipper.t, Action.Failure.t);
