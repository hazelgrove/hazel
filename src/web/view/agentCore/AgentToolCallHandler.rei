[@deriving (show({ with_path: false }), sexp, yojson)]
type action = Haz3lcore.CompositionActions.action;
[@deriving (show({ with_path: false }), sexp, yojson)]
type result =
  | Success(AgentModel.Model.t, Updated.t(CellEditor.Model.t))
  | Failure(string);
let update:
  (
    ~settings: Settings.t,
    action,
    AgentModel.Model.t,
    CodeWithStatics.Model.t,
    Haz3lcore.Id.t
  ) =>
  AgentResult.Result.t((AgentModel.Model.t, CodeWithStatics.Model.t));
