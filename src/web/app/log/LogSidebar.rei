module Model: {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = {
    messages: list(string),
    is_playing: bool,
    current_step: int,
    total_steps: int,
    show_details: bool,
  };
};
let button:
  (
    ~attrs: list(Util.WebUtil.Attr.t)=?,
    ~tooltip: string=?,
    ~onclick:
      Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.pointerEvent) =>
      Virtual_dom__.Effect.t(unit),
    ~disabled: bool=?,
    list(Virtual_dom.Vdom.Node.t)
  ) =>
  Virtual_dom.Vdom.Node.t;
let file_input:
  (
    ~onchange:
      option(Vdom_input_widgets__.Import.Js.t(Js_of_ocaml.File.file)) =>
      Virtual_dom.Vdom.Effect.t(unit),
    ~id: string,
    ~accept_extensions:
      list(
        [
          | `Extension(string)
          | `Mimetype(string)
        ],
      )
  ) =>
  Virtual_dom.Vdom.Node.t;
let progress_bar: (~current: int, ~total: int) => Virtual_dom.Vdom.Node.t;
let message_item: string => Virtual_dom.Vdom.Node.t;
let controls_section:
  (~globals: Globals.t, ~model: Model.t) => Virtual_dom.Vdom.Node.t;
let messages_section: (~model: Model.t) => Virtual_dom.Vdom.Node.t;
let debug_section:
  (~globals: Globals.t, ~log_entries_count: int) => Virtual_dom.Vdom.Node.t;
let view:
  (~globals: Globals.t, ~model: Model.t, ~log_entries_count: int) =>
  Virtual_dom.Vdom.Node.t;
let log_message: string => unit;
let log_error: string => unit;
