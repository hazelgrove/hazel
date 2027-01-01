let request:
  (
    WorkerServer.Request.batch,
    ~pos_of_key: WorkerServer.key => 'pos,
    ~dispatch: ('pos, EvalResult.Update.t) => unit,
    ~on_timeout: WorkerServer.Request.batch => unit
  ) =>
  unit;
let calculate_slide:
  (
    ~key: string,
    ~dispatch: (Util.Id.t, EvalResult.Update.t) => unit,
    ~settings: Language.CoreSettings.t,
    ~autoprobe_mode: Haz3lcore.AutoProbe.t,
    ~is_edited: bool,
    ~statics_mode: StaticsMode.t=?,
    ~ana: Language.Typ.t=?,
    CellEditor.Model.t
  ) =>
  CellEditor.Model.t;
