type proof_event =
  | EqualityLeft(string)
  | EqualityRight(string);
module Model: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {ctx_entry: Language.ProofCtx.entry};
};
module View: {
  let view:
    (
      ~globals: Globals.t,
      ~info_map: Language.Statics.Map.t,
      ~env: Language.Environment.t(Language.Exp.t),
      ~active_selection:
        option(
          (
            Language.Exp.t,
            list(Language.Var.t),
            proof_event => Ui_effect.t(unit),
          ),
        ),
      Model.t
    ) =>
    Util.WebUtil.Node.t;
};
