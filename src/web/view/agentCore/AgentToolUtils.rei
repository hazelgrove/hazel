let function_string_field: (string, Util.API.Json.t) => option(string);
let get_name: Util.API.Json.t => option(string);
let get_description: Util.API.Json.t => option(string);
type gating =
  | Ungated
  | EditGated
  | WorkbenchGated
  | OverlayGated;
type entry = {
  category: string,
  gating,
};
let registry: list((string, entry));
let category_of_tool: string => string;
let names_with_gating: gating => list(string);
let edit_tool_names: list(string);
let workbench_tool_names: list(string);
let overlay_tool_names: list(string);
