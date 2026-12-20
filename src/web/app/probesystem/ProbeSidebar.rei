let legend_view:
  (
    ~globals: Globals.t,
    ~explain_this_inject:
      ExplainThisUpdate.update => Virtual_dom__.Effect.t(unit)
  ) =>
  Virtual_dom.Vdom.Node.t;
type print_entry = {
  seq: int,
  value_str: string,
  line: option(int),
};
type panel_mode =
  | Probes
  | Prints;
type eval_mode =
  | Auto
  | Manual;
let printarium_body:
  (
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
