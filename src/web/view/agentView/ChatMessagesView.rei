module ViewComponents: {
  let prompt_view:
    (
      ~content: string,
      ~agent_inject: Agent.Update.Action.t => Virtual_dom.Vdom.Effect.t(unit),
      ~chat_id: Haz3lcore.Id.t
    ) =>
    Util.WebUtil.Node.t;
  let developer_notes_view:
    (
      ~content: string,
      ~agent_inject: Agent.Update.Action.t => Virtual_dom.Vdom.Effect.t(unit),
      ~chat_id: Haz3lcore.Id.t
    ) =>
    Util.WebUtil.Node.t;
  let context_view:
    (
      ~globals: Globals.t,
      ~code_with_statics: CodeWithStatics.Model.t,
      ~agent_view: Haz3lcore.AgentContext.Model.t,
      ~eval_result: EvalResult.Model.t,
      ~current_chat: Chat.Model.t,
      ~agent_inject: Agent.Update.Action.t => Virtual_dom.Vdom.Effect.t(unit),
      ~chat_id: Haz3lcore.Id.t
    ) =>
    Util.WebUtil.Node.t;
  let tools_view:
    (
      ~agent_model: Agent.Model.t,
      ~agent_inject: Agent.Update.Action.t => Virtual_dom.Vdom.Effect.t(unit),
      ~chat_id: Haz3lcore.Id.t
    ) =>
    Util.WebUtil.Node.t;
  let workbench_view:
    (
      ~agent_inject: Agent.Update.Action.t => Virtual_dom.Vdom.Effect.t(unit),
      ~chat_id: Haz3lcore.Id.t
    ) =>
    Util.WebUtil.Node.t;
};
type timeline_node = {
  segment: option(string),
  label: string,
  index: int,
};
let chat_messages_scroll_stamp:
  (
    ~chunked_chat: ChunkedUIChat.Model.t,
    ~awaiting_dots: bool,
    ~compaction_banner: bool,
    ~pending_content: string,
    ~pending_reasoning: string
  ) =>
  int;
module ChatMessagesScrollHook: {
  module State: {
    type t = {
      mutable stick_to_bottom: bool,
      mutable listener_id: option(Js_of_ocaml.Dom_html.event_listener_id),
      mutable last_touch: float,
      mutable following: bool,
    };
  };
  let follow_grace_ms: float;
  let now: unit => float;
  module Input: {
    type t = int;
    let sexp_of_t: t => Sexplib0.Sexp.t;
    let combine: ('a, 'b) => 'b;
  };
  let bottom_slack_px: float;
  let is_near_bottom: Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element) => bool;
  let scroll_to_bottom:
    Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element) => unit;
  let schedule_scroll_to_bottom:
    Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element) => unit;
  let create: int => Virtual_dom__Hooks.t;
  module For_testing: {
    let type_id: Core.Type_equal.Id.t(int);
  };
};
let view:
  (
    ~globals: Globals.t,
    ~agent_model: Agent.Model.t,
    ~agent_inject: Agent.Update.Action.t => Virtual_dom.Vdom.Effect.t(unit),
    ~signal: Editors.View.signal => Virtual_dom.Vdom.Effect.t(unit),
    ~code_with_statics: CodeWithStatics.Model.t,
    ~eval_result: EvalResult.Model.t
  ) =>
  Util.WebUtil.Node.t;
