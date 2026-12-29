open Haz3lcore;
open Util;
[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  ids: list(Id.t),
  panes: list((Id.t, CodeEditable.Model.t)),
  /* Borrow the whole layout from the frame that produced the panes.
     An undo already comes with the layout of the restored program. */
  layout: [@opaque] [@sexp.opaque] [@yojson.opaque] Measured.t,
};
let restore: list(Id.t) => t;
let empty: t;
let active: (t, Id.t) => bool;
let current: t => option(CodeEditable.Model.t);
let refresh: (t, CellEditor.Model.t) => t;
[@deriving (show({ with_path: false }), sexp, yojson)]
type action =
  | Open(Id.t)
  | Join
  | Close(Id.t)
  | In(Id.t, CodeEditable.Update.t)
  | Here(CodeEditable.Update.t);
let update:
  (~settings: Settings.t, action, t, CellEditor.Model.t) =>
  Updated.t((t, CellEditor.Model.t));
module View: {
  let view:
    (
      ~globals: Globals.t,
      ~signal: CellEditor.View.event => Ui_effect.t(unit),
      ~stack_action: action => Ui_effect.t(unit),
      ~inject: CellEditor.Update.t => Ui_effect.t(unit),
      ~selected: option(CellEditor.Selection.t),
      t,
      CellEditor.Model.t
    ) =>
    list(Virtual_dom.Vdom.Node.t);
};
