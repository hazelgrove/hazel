let alias_view: string => Util.WebUtil.Node.t;
let typ_budget: int;
let typ_within: (int, Language.Typ.t) => bool;
let outline_text: Language.Typ.t => string;
let ctx_view: (~globals: Globals.t, Language.Ctx.t) => Util.WebUtil.Node.t;
let view:
  (~globals: Globals.t, option(Language.Statics.Info.t)) =>
  Util.WebUtil.Node.t;
