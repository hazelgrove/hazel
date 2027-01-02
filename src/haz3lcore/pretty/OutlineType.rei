/* [ty] is named once, in its enclosing type, by Naming.called_applied. */
let make:
  (~settings: ExpToSegment.Settings.t, ~ctx: Language.Ctx.t, Language.Typ.t) =>
  ValueOutline.node((Language.Ctx.t, Language.Typ.t));
