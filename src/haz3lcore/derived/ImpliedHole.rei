let site: Zipper.t => option((Util.Direction.t, Util.Id.t));
let at_gap:
  (MakeTerm.completion_snapshot, (Util.Direction.t, Util.Id.t)) =>
  option(Util.Id.t);
let at_caret:
  (
    ~root: Sort.t,
    ~syntax: CachedSyntax.t=?,
    ~statics: CachedStatics.t,
    Zipper.t
  ) =>
  option(Language.Info.t);
