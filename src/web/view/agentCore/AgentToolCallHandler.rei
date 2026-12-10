[@deriving (show({with_path: false}), sexp, yojson)]
type action = Haz3lcore.CompositionActions.action;
[@deriving (show({with_path: false}), sexp, yojson)]
type result =
  | Success(AgentModel.Model.t, Updated.t(CellEditor.Model.t))
  | Failure(string);
let elaborated_of_syntax: Haz3lcore.CachedSyntax.t => Language.Exp.t;
let apply_overlay_action:
  (
    ~tool_label: string,
    ~resolve_path:
      (Haz3lcore.HighLevelNodeMap.t, string) => option(Haz3lcore.Id.t),
    ~perform:
      (
        ~info_map: Language.StaticsBase.Map.t,
        ~syntax: Haz3lcore.CachedSyntax.t,
        Haz3lcore.Zipper.t,
        Haz3lcore.Id.t
      ) =>
      option((Haz3lcore.Zipper.t, bool)),
    ~paths: list(string),
    ~agent: AgentModel.Model.t,
    ~editor: CodeWithStatics.Model.t,
    ~chat_id: Haz3lcore.Id.t
  ) =>
  AgentResult.Result.t((AgentModel.Model.t, CodeWithStatics.Model.t));
let update:
  (
    ~settings: Settings.t,
    action,
    AgentModel.Model.t,
    CodeWithStatics.Model.t,
    Haz3lcore.Id.t
  ) =>
  AgentResult.Result.t((AgentModel.Model.t, CodeWithStatics.Model.t));
