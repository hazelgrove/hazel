[@deriving (show({ with_path: false }), sexp, yojson)]
type t;
let empty: t;
let record: (~from: Page.Model.t, Page.Model.t, t) => t;
type navigation = {
  change: option(Editors.Update.t),
  selection: Editors.Selection.t,
  move: Editors.Update.t,
};

let travel: (Util.Direction.t, Page.Model.t, t) => option((navigation, t));
