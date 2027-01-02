open Language;
open ValueOutline;
let visible: Ctx.t => list(Ctx.entry);
let split: Ctx.t => (list(Ctx.entry), option(Lazy.t(list(Ctx.entry))));
let name: Ctx.entry => string;
let is_module: (Ctx.t, Ctx.entry) => bool;
let search:
  (~reveal: ref(Id.Set.t)=?, ~ctx: Ctx.t, ~query: string, list(Ctx.entry)) =>
  list(Ctx.entry);
type section =
  | Local
  | Modules
  | Prelude;
let title: section => string;
let closed: folds;
let layout:
  (
    ~width: int,
    ~rows: int,
    ~fit_rows: int=?,
    ~folds: folds,
    section,
    list(Ctx.entry)
  ) =>
  out(Ctx.entry);
let bindings: list(out(Ctx.entry)) => list(Ctx.entry);
