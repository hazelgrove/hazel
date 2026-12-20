[@deriving (show({ with_path: false }), sexp, yojson)]
type action_wrapper =
  | Action(CompositionActions.action)
  | DocsRequest(string)
  | Failure(string);
module Local: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = list(Util.API.Json.t);
  let docs_tools: list(Util.API.Json.t);
  let tools: list(Util.API.Json.t);
  let get_optional_string: (Util.API.Json.t, string) => option(string);
  let syntax_projector_kind_of_string: string => Language.ProjectorKind.t;
  let action_of:
    (~tool_name: string, ~args: Util.API.Json.t) => action_wrapper;
  let action_of_editor:
    (~tool_name: string, ~args: Util.API.Json.t) => action_wrapper;
};
module Public: {
  let tools: list(Util.API.Json.t);
  let action_of:
    (~tool_name: string, ~args: Util.API.Json.t) => action_wrapper;
};
