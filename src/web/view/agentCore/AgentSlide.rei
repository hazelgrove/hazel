[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  editor: CellEditor.Model.t,
  agent: Agent.Model.t,
};
let create: CellEditor.Model.t => t;
let result:
  (
    ~settings: Settings.t,
    ~background: bool,
    ~calculate:
      (
        ~settings: Language.CoreSettings.t,
        ~autoprobe_mode: Haz3lcore.AutoProbe.t,
        ~is_edited: bool,
        CellEditor.Model.t
      ) =>
      CellEditor.Model.t,
    EvalResult.Update.t,
    t
  ) =>
  Updated.t(t);
let update:
  (
    ~settings: Settings.t,
    ~schedule_action: Agent.Update.Action.t => unit,
    ~background: bool,
    ~calculate:
      (
        ~settings: Language.CoreSettings.t,
        ~autoprobe_mode: Haz3lcore.AutoProbe.t,
        ~is_edited: bool,
        CellEditor.Model.t
      ) =>
      CellEditor.Model.t,
    Agent.Update.Action.t,
    t
  ) =>
  Updated.t(t);
let restore:
  (
    ~settings: Settings.t,
    ~calculate:
      (
        ~settings: Language.CoreSettings.t,
        ~autoprobe_mode: Haz3lcore.AutoProbe.t,
        ~is_edited: bool,
        CellEditor.Model.t
      ) =>
      CellEditor.Model.t,
    t
  ) =>
  t;
