let view:
  (
    ~globals: Globals.t,
    ~ctx: Language.Ctx.t,
    ~together: list(Language.Typ.t)=?,
    ~beside: Language.Typ.names=?,
    ~binder: Language.Id.t=?,
    ~of_constructor: bool=?,
    ~settings: Haz3lcore.ExpToSegment.Settings.t=?,
    ~lay_out: Haz3lcore.Base.segment => Haz3lcore.Base.segment=?,
    Language.Typ.t
  ) =>
  Virtual_dom.Vdom.Node.t;
