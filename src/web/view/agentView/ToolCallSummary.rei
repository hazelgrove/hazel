[@deriving (show({ with_path: false }), sexp)]
type category =
  | Edit
  | Read
  | View
  | Projector
  | Probe
  | Statics
  | Workbench;
[@deriving (show({ with_path: false }), sexp)]
type t = {
  category,
  signifier: option(string),
  jump_paths: list(string),
  persists: bool,
};
let category_class: category => string;
let display_name_for: Util.OpenRouter.Reply.Model.tool_call => string;
let of_tool_call: Util.OpenRouter.Reply.Model.tool_call => option(t);
