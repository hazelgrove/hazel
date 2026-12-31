[@deriving (show({ with_path: false }), sexp, yojson)]
type t;
let empty: t;
let record: (Page.Model.t, t) => t;
let travel:
  (Util.Direction.t, Page.Model.t, t) =>
  option(
    ((option(Editors.Update.t), Editors.Selection.t, Editors.Update.t), t),
  );
