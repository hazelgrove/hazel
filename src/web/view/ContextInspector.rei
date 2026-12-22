let alias_view: string => Util.WebUtil.Node.t;
let ctx_view:
  (~globals: Globals.t, ~scope_ctx: Language.Ctx.t=?, Language.Ctx.t) =>
  Util.WebUtil.Node.t;
let view:
  (~globals: Globals.t, option(Language.Statics.Info.t)) =>
  Util.WebUtil.Node.t;
