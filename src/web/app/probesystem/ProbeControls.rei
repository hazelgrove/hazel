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
let auto_probe_toggle:
  (~globals: Globals.t, ~is_new: bool) => Virtual_dom.Vdom.Node.t;
let samples_toggle:
  (
    ~explain_this_inject:
      ExplainThisUpdate.update => Virtual_dom__.Effect.t(unit),
    ~is_new: bool
  ) =>
  Virtual_dom.Vdom.Node.t;
let quick_ref_panel:
  (
    ~globals: Globals.t,
    ~context_clss: list(string),
    ~new_flags: list(feature)=?,
    list(feature)
  ) =>
  list(Util.WebUtil.Node.t);
