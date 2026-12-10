let div_cs:
  (list(string), Virtual_dom.Vdom.Node.t) => Virtual_dom.Vdom.Node.t;
let legend_sample:
  (
    ~indicated: bool,
    ~mode: Language.Sample.Window.mode,
    ~ap_id: option(Language.Id.t),
    ~indicated_call: option(Language.Id.t),
    ~cursor_stack: Language.CallStack.t,
    ~sample_stack: Language.CallStack.t,
    ~step_range: (int, int),
    ~focus_step_range: option((int, int)),
    ~caption: string
  ) =>
  Virtual_dom.Vdom.Node.t;
let legend_item:
  (~tooltip: string, Util.WebUtil.Node.t) => Util.WebUtil.Node.t;
let legend_view:
  (
    ~globals: Globals.t,
    ~explain_this_inject:
      ExplainThisUpdate.update => Virtual_dom__.Effect.t(unit)
  ) =>
  Virtual_dom.Vdom.Node.t;
let toggle_controls_view:
  (
    ~globals: Globals.t,
    ~explain_this_inject:
      ExplainThisUpdate.update => Virtual_dom__.Effect.t(unit)
  ) =>
  Virtual_dom.Vdom.Node.t;
let toggle:
  (
    ~tooltip: string,
    ~explain_this_inject:
      ExplainThisUpdate.update => Virtual_dom__.Effect.t(unit),
    ~label1: string,
    ~label2: string,
    ~active: bool,
    ~action: Haz3lcore.ProbeProj.Settings.set_action
  ) =>
  Virtual_dom.Vdom.Node.t;
let settings:
  (
    ~globals: Globals.t,
    ~explain_this_inject:
      ExplainThisUpdate.update => Virtual_dom__.Effect.t(unit)
  ) =>
  Util.WebUtil.Node.t;
let sketch_view:
  (
    ~globals: Globals.t,
    ~explain_this_inject:
      ExplainThisUpdate.update => Virtual_dom__.Effect.t(unit)
  ) =>
  Util.WebUtil.Node.t;
type print_entry = {
  seq: int,
  value_str: string,
  line: option(int),
};
let collect_print_entries:
  (Language.Sample.Map.t, Haz3lcore.Measured.t) => list(print_entry);
type panel_mode =
  | Probes
  | Prints;
let mode: ref(panel_mode);
type eval_mode =
  | Auto
  | Manual;
let eval_mode_ref: ref(eval_mode);
let cached_print_entries: ref(option(list(print_entry)));
let mode_title:
  (
    ~explain_this_inject:
      ExplainThisUpdate.update => Virtual_dom__.Effect.t(unit)
  ) =>
  Util.WebUtil.Node.t;
let run_button:
  (
    ~explain_this_inject:
      ExplainThisUpdate.update => Virtual_dom__.Effect.t(unit),
    ~editor: CodeEditable.Model.t
  ) =>
  Virtual_dom.Vdom.Node.t;
let render_print_entry: print_entry => Util.WebUtil.Node.t;
let printarium_body:
  (
    ~explain_this_inject:
      ExplainThisUpdate.update => Virtual_dom__.Effect.t(unit),
    ~editor: CodeEditable.Model.t
  ) =>
  list(Util.WebUtil.Node.t);
let printarium:
  (
    ~explain_this_inject:
      ExplainThisUpdate.update => Virtual_dom__.Effect.t(unit),
    ~editor: CodeEditable.Model.t
  ) =>
  list(Util.WebUtil.Node.t);
let probearium:
  (
    ~globals: Globals.t,
    ~explain_this_inject:
      ExplainThisUpdate.update => Virtual_dom__.Effect.t(unit),
    ~editor: CodeEditable.Model.t
  ) =>
  list(Util.WebUtil.Node.t);
let view:
  (
    ~globals: Globals.t,
    ~cursor: Cursor.cursor(Editors.Update.t),
    ~explain_this_inject:
      ExplainThisUpdate.update => Virtual_dom__.Effect.t(unit),
    ~editor: CodeEditable.Model.t
  ) =>
  Virtual_dom.Vdom.Node.t;
