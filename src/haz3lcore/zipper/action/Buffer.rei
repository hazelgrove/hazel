let buffer_clear: Zipper.t => Zipper.t;
let set_tydi_buffer: (option(Language.Info.t), Zipper.t) => Zipper.t;
let set_llm_buffer: (Zipper.t, string) => Zipper.t;
let buffer_accept: Zipper.t => option(Zipper.t);
let go:
  (~ci: option(Language.Info.t), Action.buffer, Zipper.t) =>
  Util.Result.t(Zipper.t, Action.Failure.t);
