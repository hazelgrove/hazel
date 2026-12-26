let site: Zipper.t => option((Util.Direction.t, Util.Id.t));
let slot: CanonicalCompletion.insertion => option((Util.Id.t, int));
let resolve: (Segment.t, (Util.Id.t, int)) => option(Util.Id.t);
let at_caret:
  (
    ~root: Sort.t,
    ~syntax: CachedSyntax.t=?,
    ~statics: CachedStatics.t,
    Zipper.t
  ) =>
  option(Language.Info.t);
