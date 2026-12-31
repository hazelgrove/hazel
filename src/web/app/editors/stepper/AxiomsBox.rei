module Model: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    filter: Util.Calc.t(string),
    all_rules: Util.Calc.saved(Language.ProofCtx.t),
    filtered_rewrites: Util.Calc.saved(list(AssumptionBox.Model.t)),
  };
  let init: t;
};
module Update: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | SetFilter(string);
  let update: (~settings: 'a, t, Model.t) => Updated.t(Model.t);
  let calculate:
    (
      ~info_map: Util.Calc.t(Language.Statics.Map.t),
      ~ctx: Util.Calc.t(Language.SemanticCtx.t),
      ~selected_exp: Util.Calc.t(option(Language.Exp.t)),
      Model.t
    ) =>
    Model.t;
};
module Selection: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = unit;
  let get_cursor_info: (~selection: t, Model.t) => Cursor.cursor(Update.t);
};
module View: {
  let view:
    (
      ~globals: Globals.t,
      ~info_map: Language.Statics.Map.t,
      ~env: Language.Environment.t(Language.Exp.t),
      ~full_exp: Language.Exp.t,
      ~selected_exp: option(Language.Exp.t),
      ~inject: Update.t => Ui_effect.t(unit),
      ~take_focus: Selection.t => Ui_effect.t(unit),
      ~add_axiom_step:
        (string, int, Language.Exp.t, Util.Direction.t, string) =>
        Ui_effect.t(unit),
      Model.t
    ) =>
    list(Util.WebUtil.Node.t);
};
