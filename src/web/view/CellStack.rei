open Util;
[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  ids: list(Id.t),
  panes: list((Id.t, CodeEditable.Model.t)),
};
let restore: list(Id.t) => t;
let active: (t, Id.t) => bool;
let refresh: (t, CellEditor.Model.t) => t;
[@deriving (show({ with_path: false }), sexp, yojson)]
type action =
  | Open(Id.t)
  | Join
  | Close(Id.t)
  | Leave(Id.t, Direction.t)
  | In(Id.t, CodeEditable.Update.t);
let update:
  (~settings: Settings.t, action, t, CellEditor.Model.t) =>
  Updated.t((t, CellEditor.Model.t));
