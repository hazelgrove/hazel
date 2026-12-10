module ScrollIntoViewHook: {
  let create: unit => Virtual_dom__Hooks.t;
  module For_testing: {
    let type_id: Core.Type_equal.Id.t(unit);
  };
};
let scroll_active_into_view: Util.WebUtil.Attr.t;
let jump_to: (~globals: Globals.t, Util.Id.t, 'a) => Ui_effect.t(unit);
let problem_status_view:
  (~globals: Globals.t, Language.Info.t) => Util.WebUtil.Node.t;
let line_num_view:
  (
    Util.Id.t,
    Haz3lcore.Measured.t,
    int => option(int),
    Util.Id.t => option(Util.Id.t)
  ) =>
  Util.WebUtil.Node.t;
let row_view:
  (
    ~globals: Globals.t,
    ~cursor_id: option(Util.Id.t),
    ~expanded: list(Util.Id.t),
    ~measured: Haz3lcore.Measured.t,
    ~row_to_line: int => option(int),
    ~nearest_measured_id: Util.Id.t => option(Util.Id.t),
    ~show_line_numbers: bool,
    ~cls: string,
    Util.Id.t,
    Util.WebUtil.Node.t
  ) =>
  Util.WebUtil.Node.t;
let legend_view:
  list((SidebarModel.Settings.problem_category, int)) => Util.WebUtil.Node.t;
let section_view:
  (
    ~title: string,
    ~cls: string,
    ~collapsed: bool,
    ~on_toggle:
      Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.mouseEvent) =>
      Virtual_dom__.Effect.t(unit),
    list(Virtual_dom.Vdom.Node.t)
  ) =>
  Virtual_dom.Vdom.Node.t;
let problem_row:
  (
    ~globals: Globals.t,
    ~cursor_id: option(Util.Id.t),
    ~expanded: list(Util.Id.t),
    ~show_line_numbers: bool,
    Haz3lcore.ProblemCollection.located_problem
  ) =>
  Util.WebUtil.Node.t;
let nav_btn:
  (
    ~globals: Globals.t,
    ~direction: Util.Direction.t,
    ~label: string,
    ~tooltip: string
  ) =>
  Util.WebUtil.Node.t;
let view:
  (
    ~globals: Globals.t,
    ~cursor: Cursor.cursor(Editors.Update.t),
    ~collection: Haz3lcore.ProblemCollection.problem_collection
  ) =>
  Util.WebUtil.Node.t;
