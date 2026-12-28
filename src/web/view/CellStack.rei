open Util;
[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  zoom: option(Id.t),
  ids: list(Id.t),
  panes: list((Id.t, CodeEditable.Model.t)),
};
let restore: (~zoom: Id.t=?, list(Id.t)) => t;
let active: (t, Id.t) => bool;
let keep_zoom: (t, CellEditor.Model.t) => CellEditor.Model.t;
/* Restore a live zoom and follow the surviving pieces of open editors
   after a change elsewhere in the program. */
let keep_view:
  (~rows: bool=?, t, CellEditor.Model.t) => (t, CellEditor.Model.t);
let refresh: (t, CellEditor.Model.t) => t;
[@deriving (show({ with_path: false }), sexp, yojson)]
type action =
  | Open(Id.t)
  | Zoom(Id.t)
  | ZoomOut
  | Join
  | Close(Id.t)
  | Leave(Id.t, Direction.t)
  /* On this cell, or on the current one if there is no such cell now. */
  | In(Id.t, CodeEditable.Update.t)
  /* On the cell that is current when the action runs. */
  | Here(CodeEditable.Update.t);
let update:
  (~settings: Settings.t, action, t, CellEditor.Model.t) =>
  Updated.t((t, CellEditor.Model.t));

module View: {
  let view:
    (
      ~stack_action: action => Ui_effect.t(unit),
      ~inject: CellEditor.Update.t => Ui_effect.t(unit),
      ~selected: option(CellEditor.Selection.t),
      ~dynamics: bool,
      ~draw:
        (
          ~inject: CellEditor.Update.t => Ui_effect.t(unit),
          ~escape: option(Direction.t => Ui_effect.t(unit)),
          ~selected: option(CellEditor.Selection.t),
          ~cull: bool,
          ~status: bool,
          CellEditor.Model.t
        ) =>
        Virtual_dom.Vdom.Node.t,
      t,
      CellEditor.Model.t
    ) =>
    list(Virtual_dom.Vdom.Node.t);
};
