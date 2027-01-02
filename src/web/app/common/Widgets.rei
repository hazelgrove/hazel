let button:
  (
    ~clss: list(string)=?,
    ~tooltip: string=?,
    Virtual_dom.Vdom.Node.t,
    Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.mouseEvent) =>
    Virtual_dom__.Effect.t(unit)
  ) =>
  Virtual_dom.Vdom.Node.t;
let button_named:
  (
    ~attrs: list(Virtual_dom.Vdom.Attr.t)=?,
    ~tooltip: string=?,
    Virtual_dom.Vdom.Node.t,
    Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.mouseEvent) =>
    Virtual_dom__.Effect.t(unit)
  ) =>
  Virtual_dom.Vdom.Node.t;
let button_d:
  (
    ~tooltip: string=?,
    Virtual_dom.Vdom.Node.t,
    Virtual_dom.Vdom.Effect.t(unit),
    ~disabled: bool
  ) =>
  Virtual_dom.Vdom.Node.t;
let link:
  (~tooltip: string=?, Virtual_dom.Vdom.Node.t, string) => Util.WebUtil.Node.t;
let toggle:
  (
    ~tooltip: string=?,
    string,
    bool,
    Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.pointerEvent) =>
    Virtual_dom__.Effect.t(unit)
  ) =>
  Virtual_dom.Vdom.Node.t;
let toggle_named:
  (
    ~name: string=?,
    ~tooltip: string=?,
    string,
    bool,
    Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.pointerEvent) =>
    Virtual_dom__.Effect.t(unit)
  ) =>
  Virtual_dom.Vdom.Node.t;
let file_select_button_named:
  (
    ~tooltip: string=?,
    ~accept:
      list(
        [
          | `Extension(string)
          | `Mimetype(string)
        ],
      )
        =?,
    string,
    Virtual_dom.Vdom.Node.t,
    option(Vdom_input_widgets__.Import.Js.t(Js_of_ocaml.File.file)) =>
    Virtual_dom.Vdom.Effect.t(unit)
  ) =>
  Virtual_dom.Vdom.Node.t;
