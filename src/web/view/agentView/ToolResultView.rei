let render_segment:
  (~globals: Globals.t, ~shallow_complete: bool=?, Haz3lcore.Segment.t) =>
  Util.WebUtil.Node.t;
let render_text: (~globals: Globals.t, string) => Util.WebUtil.Node.t;
let render_pretty_args: Util.API.Json.t => Util.WebUtil.Node.t;
let category_icon: ToolCallSummary.category => Util.WebUtil.Node.t;
let first_resolving_id:
  (~node_map: option(Haz3lcore.HighLevelNodeMap.t), list(string)) =>
  option(Haz3lcore.Id.t);
let view:
  (
    ~globals: Globals.t,
    ~node_map: Haz3lcore.HighLevelNodeMap.t=?,
    ~tool_result: Haz3lcore.AgentToolResult.tool_result,
    ~toggle_expanded:
      Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.mouseEvent) =>
      Virtual_dom.Vdom.Effect.t(unit),
    unit
  ) =>
  Util.WebUtil.Node.t;
