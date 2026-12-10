[@deriving (show({with_path: false}), sexp)]
type category =
  | Edit
  | Read
  | View
  | Projector
  | Probe
  | Statics
  | Workbench;
[@deriving (show({with_path: false}), sexp)]
type t = {
  category,
  signifier: option(string),
  jump_paths: list(string),
  persists: bool,
};
let category_class: category => string;
let max_free_text_len: int;
let truncate_free_text: string => string;
let join_paths: list(string) => string;
let get_field: (Util.API.Json.t, string) => option(Util.API.Json.t);
let get_string_field: (Util.API.Json.t, string) => option(string);
let get_string_list_field: (Util.API.Json.t, string) => option(list(string));
let paths_signifier: list(string) => option(string);
let paths_signifier_with_kind:
  (Util.API.Json.t, list(string)) => option(string);
let display_name_for: Util.OpenRouter.Reply.Model.tool_call => string;
let of_tool_call: Util.OpenRouter.Reply.Model.tool_call => option(t);
