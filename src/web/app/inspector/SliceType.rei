type path = list(int);
type click = {
  at: path,
  ctrl: bool,
  alt: bool,
};
type look = {
  tint: path => option(string),
  demand: option(Language.TypSlice.t),
};
type part = {
  at: path,
  fold: bool,
};
let placed:
  (~folds: list(Language.TypFold.t), ~from: path, Language.Typ.t) =>
  (Language.Typ.t, Language.Id.Map.t(part));
let view:
  (
    ~globals: Globals.t,
    ~shown_as: Haz3lcore.JointProbeMarks.shown_as,
    ~look: look=?,
    ~on_click: click => Ui_effect.t(unit),
    ~on_menu: (path, float, float) => Ui_effect.t(unit),
    ~folds: list(Language.TypFold.t),
    Language.Typ.t
  ) =>
  Virtual_dom.Vdom.Node.t;
let draw_in_probes:
  (
    ~globals: Globals.t,
    ~held: list((Language.Id.t, string)),
    ~pick: (Language.JointProbe.node, path) => Ui_effect.t(unit),
    ~menu: (Language.JointProbe.node, path, float, float) => Ui_effect.t(unit)
  ) =>
  unit;
