type target = {
  site: Util.Id.t,
  ids: Util.Id.Set.t,
  name: string,
};
let target:
  (~id: Util.Id.t=?, Language.Statics.Map.t, Zipper.t) =>
  Result.t(target, string);
let go:
  (
    ~root: Sort.t,
    ~settings: Language.CoreSettings.t=?,
    ~statics: CachedStatics.t=?,
    ~id: Util.Id.t=?,
    Token.t,
    Zipper.t
  ) =>
  Result.t(Zipper.t, string);
