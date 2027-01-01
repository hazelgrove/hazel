type shelf =
  | Pinned
  | Others;
type place = {
  line: int,
  col: int,
};
type item = {
  id: Language.Id.t,
  index: int,
  probe: Haz3lcore.TypeProj.probe,
  key: option(Haz3lcore.JointProbeMarks.key),
  local: Haz3lcore.TypeProj.M.action => Ui_effect.t(unit),
  glyph: string,
  typ: string,
  code: string,
  place: option(place),
};
let one_line: string => string;
let items:
  (
    ~edit: Haz3lcore.Action.t => Ui_effect.t(unit),
    ~dynamics: Language.Sample.Map.t,
    ~syntax: Haz3lcore.CachedSyntax.t,
    Haz3lcore.ZipperBase.t,
    Language.Statics.Map.t
  ) =>
  list(item);
let in_code_order: list(item) => list(item);
let view:
  (
    ~globals: Globals.t,
    ~probe: Haz3lcore.Action.probe => Ui_effect.t(unit),
    ~refresh: unit => Ui_effect.t(unit),
    list(item)
  ) =>
  Virtual_dom.Vdom.Node.t;
let fitting: (~width: float, ~more: float, list(float)) => int;
let fit: unit => unit;
