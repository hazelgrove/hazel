type target = {
  site: Util.Id.t,
  ids: Util.Id.Set.t,
  name: string,
};
let target:
  (~id: Util.Id.t=?, Language.Statics.Map.t, Zipper.t) =>
  Result.t(target, string);
/* Check the proposed change in a program containing the edited cell. */
let verify:
  (
    ~before: Language.Statics.Map.t,
    ~after: Language.Statics.Map.t,
    ~uses_before: Util.Id.Set.t=?,
    ~site: Util.Id.t,
    ~old_name: string,
    string
  ) =>
  result(unit, string);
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
