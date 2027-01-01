module Model: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {expanded_paths: list(string)};
};
module Utils: {
  let init: unit => Model.t;
  let add_paths: (list(string), Model.t) => Model.t;
  let remove_paths: (list(string), Model.t) => Model.t;
  let nodes: (Zipper.t, Language.Statics.Map.t) => HighLevelNodeMap.t;
  let freshen_paths:
    (Model.t, HighLevelNodeMap.t) => (Model.t, list(Util.Id.t));
};
module Update: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type action =
    | Expand(list(string))
    | Collapse(list(string));
  let update: (action, Model.t) => Model.t;
};
