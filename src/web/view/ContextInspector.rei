let alias_view: string => Util.WebUtil.Node.t;
let ctx_view:
  (~width: int=?, ~globals: Globals.t, Language.Ctx.t) => Util.WebUtil.Node.t;
let view:
  (~width: int=?, ~globals: Globals.t, option(Language.Statics.Info.t)) =>
  Util.WebUtil.Node.t;
