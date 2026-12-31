let view:
  (
    ~globals: Globals.t,
    ~ctx: Language.Ctx.t,
    ~typ_kind: Language.TypKind.t,
    Language.Ctx.kind
  ) =>
  Util.WebUtil.Node.t;
