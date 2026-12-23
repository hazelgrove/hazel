let alias_view: string => Util.WebUtil.Node.t;
/* An entry of a context, with its types as they read where that is in scope. */
let context_entry_view:
  (~globals: Globals.t, ~ctx: Language.Ctx.t, Language.Ctx.entry) =>
  Util.WebUtil.Node.t;
let ctx_view: (~globals: Globals.t, Language.Ctx.t) => Util.WebUtil.Node.t;
let view:
  (~globals: Globals.t, option(Language.Statics.Info.t)) =>
  Util.WebUtil.Node.t;
