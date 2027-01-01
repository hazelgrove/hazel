let alias_view: string => Util.WebUtil.Node.t;
let context_entry_view:
  (
    ~globals: Globals.t,
    ~ctx: Language.Ctx.t,
    ~beside: Language.Typ.names,
    Language.Ctx.entry
  ) =>
  Util.WebUtil.Node.t;
let ctx_view: (~globals: Globals.t, Language.Ctx.t) => Util.WebUtil.Node.t;
let view:
  (~globals: Globals.t, option(Language.Statics.Info.t)) =>
  Util.WebUtil.Node.t;
let entry_key: Language.Ctx.entry => string;
