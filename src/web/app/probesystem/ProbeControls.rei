[@deriving eq]
type feature =
  | AutoProbe
  | SamplesToggle
  | Console
  | AddProbe
  | SeeVars
  | Pin
  | StepInto
  | NavSamples
  | NavProbes
  | Resize
  | ExpandProbe
  | FocusProbe
  | FocusEditor
  | IconEmpty
  | IconPinHidden
  | IconOutsideFocus
  | Legend;
let mem: (list(feature), feature) => bool;
let kbd: string => Util.WebUtil.Node.t;
let arrow_icon:
  [
    | `Down
    | `Left
    | `Right
    | `Up
  ] =>
  Virtual_dom.Vdom.Node.t;
let auto_probe_toggle:
  (~globals: Globals.t, ~is_new: bool) => Virtual_dom.Vdom.Node.t;
let samples_toggle:
  (
    ~explain_this_inject:
      ExplainThisUpdate.update => Virtual_dom__.Effect.t(unit),
    ~is_new: bool
  ) =>
  Virtual_dom.Vdom.Node.t;
let quick_ref_row:
  (
    ~shortcut: string=?,
    ~click_shortcut: string=?,
    ~click_shortcut2: string=?,
    ~badge_cls: string=?,
    ~row_clss: list(string)=?,
    string,
    list(Util.WebUtil.Node.t)
  ) =>
  Util.WebUtil.Node.t;
let quick_ref_divider: Util.WebUtil.Node.t;
let qr_row:
  (~meta: string, ~new_flags: list(feature), feature) =>
  option(Util.WebUtil.Node.t);
let qr_table_rows:
  (~new_flags: list(feature), list(feature)) => list(Util.WebUtil.Node.t);
let quick_ref_panel:
  (
    ~context_clss: list(string),
    ~new_flags: list(feature)=?,
    list(feature)
  ) =>
  list(Util.WebUtil.Node.t);
