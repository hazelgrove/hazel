type exclusion =
  | Tutorial
  | Exercises
  | Derivation;

type target = {
  agent: Agent.Model.t,
  editor: CellEditor.Model.t,
  action: Agent.Update.Action.t => Editors.Update.t,
};

type availability =
  | Available(target)
  | Excluded(exclusion);

let availability: Editors.Model.t => availability;
let view:
  (
    ~globals: Globals.t,
    ~editors_inject: Editors.Update.t => Virtual_dom.Vdom.Effect.t(unit),
    ~editors: Editors.Model.t,
    ~signal: Editors.View.signal => Virtual_dom.Vdom.Effect.t(unit)
  ) =>
  Util.WebUtil.Node.t;
