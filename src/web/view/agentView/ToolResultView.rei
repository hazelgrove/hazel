let render_segment:
  (~globals: Globals.t, ~shallow_complete: bool=?, Haz3lcore.Segment.t) =>
  Util.WebUtil.Node.t;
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
