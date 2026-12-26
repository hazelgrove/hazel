let at_caret:
  (
    ~root: Sort.t,
    ~syntax: CachedSyntax.t=?,
    ~statics: CachedStatics.t,
    Zipper.t
  ) =>
  option(Language.Info.t);
