/* Context-menu / command-palette front-end. */
let menu_items:
  (~info_map: Language.Statics.Map.t, ~term: Language.Exp.t, Zipper.t) =>
  list((Action.refactor, string, string));
