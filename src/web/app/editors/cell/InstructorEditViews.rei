let title_input_id: string;
let module_name_input_id: string;
let prompt_input_id: string;
let title_view:
  (
    ~instructor_mode: bool,
    ~is_editing: bool,
    ~title: string,
    ~on_focus_textbox:
      Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.focusEvent) => Ui_effect.t(unit),
    ~toggle_editing:
      Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.mouseEvent) => Ui_effect.t(unit),
    ~update_title: string => Ui_effect.t(unit)
  ) =>
  Virtual_dom.Vdom.Node.t;
let module_name_view:
  (
    ~instructor_mode: bool,
    ~is_editing: bool,
    ~module_name: string,
    ~on_focus_textbox:
      Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.focusEvent) => Ui_effect.t(unit),
    ~toggle_editing:
      Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.mouseEvent) => Ui_effect.t(unit),
    ~update_module_name: string => Ui_effect.t(unit)
  ) =>
  Virtual_dom.Vdom.Node.t;
let prompt_view:
  (
    ~globals: Globals.t,
    ~inject_explainthis: ExplainThisUpdate.update => Ui_effect.t(unit),
    ~instructor_mode: bool,
    ~is_editing: bool,
    ~prompt: string,
    ~on_focus_textbox:
      Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.focusEvent) => Ui_effect.t(unit),
    ~toggle_editing:
      Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.mouseEvent) => Ui_effect.t(unit),
    ~update_prompt: string => Ui_effect.t(unit)
  ) =>
  Virtual_dom.Vdom.Node.t;
