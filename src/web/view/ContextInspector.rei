let alias_body:
  (Language.TyVar.t, Language.Id.t, Language.Typ.t) => Language.Typ.t;
let alias_view: string => Util.WebUtil.Node.t;
let ctx_view: (~globals: Globals.t, Language.Ctx.t) => Util.WebUtil.Node.t;
let view:
  (~globals: Globals.t, option(Language.Statics.Info.t)) =>
  Util.WebUtil.Node.t;
