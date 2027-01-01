open Util;
open HighLevelNodeMap.Public;

module Model = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    // Store paths, not ids, as ids may change with binding edits
    // Definitely a thought experiment, can revisit in future
    expanded_paths: list(string),
  };
};

module Utils = {
  let init = (): Model.t => {
    { expanded_paths: [] };
  };

  let add_paths = (paths: list(string), agent_view: Model.t): Model.t => {
    expanded_paths: List.append(paths, agent_view.expanded_paths),
  };

  let remove_paths = (paths: list(string), agent_view: Model.t): Model.t => {
    expanded_paths:
      List.filter(
        ~f=p => !List.mem(paths, p, ~equal=Poly.equal),
        agent_view.expanded_paths,
      ),
  };

  /* Removing the last binding leaves no node map and no expansions. */
  let nodes = (z, info_map) =>
    HighLevelNodeMap.build(z, info_map)
    |> Option.value(~default=Id.Map.empty);

  /* Resolve each path once. The chat saves the surviving names and the
     printer uses their current ids, including after a binding edit. */
  let freshen_paths = (model: Model.t, node_map: HighLevelNodeMap.t) => {
    let (expanded_paths, ids) =
      List.filter_map(model.expanded_paths, ~f=path =>
        Option.map(path_to_id_opt(node_map, path), ~f=id => (path, id))
      )
      |> List.unzip;
    ({ expanded_paths: expanded_paths }: Model.t, ids);
  };
};

module Update = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type action =
    | Expand(list(string))
    | Collapse(list(string));

  let update = (action: action, model: Model.t): Model.t => {
    switch (action) {
    | Expand(paths) => Utils.add_paths(paths, model)
    | Collapse(paths) => Utils.remove_paths(paths, model)
    };
  };
};
