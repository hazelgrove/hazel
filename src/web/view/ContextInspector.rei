let alias_view: string => Util.WebUtil.Node.t;
let jump_to: Language.Ctx.entry => Globals.Update.t;
let context_entry_view:
  (~globals: Globals.t, Language.Ctx.entry) => Util.WebUtil.Node.t;
let ctx_view: (~globals: Globals.t, Language.Ctx.t) => Util.WebUtil.Node.t;
let ctx_sorts_view:
  (~globals: Globals.t, Language.Statics.Info.t) => list(Util.WebUtil.Node.t);
let view:
  (~globals: Globals.t, option(Language.Statics.Info.t)) =>
  Util.WebUtil.Node.t;
