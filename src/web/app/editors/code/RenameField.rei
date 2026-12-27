[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  site: option(Util.Id.t),
  row: option(Util.Id.t),
  highlights: list((Util.Id.t, option(Language.Sort.t))),
  name: string,
  error: option(string),
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type action =
  | Open(option(Util.Id.t))
  | Submit(t, string)
  | Cancel;

let start:
  (
    ~settings: Language.CoreSettings.t=?,
    option(Util.Id.t),
    Haz3lcore.Editor.t,
    Haz3lcore.CachedStatics.t
  ) =>
  t;
let view:
  (
    ~inject: action => Ui_effect.t(unit),
    ~font_metrics: FontMetrics.t,
    Haz3lcore.Editor.t,
    t
  ) =>
  Virtual_dom.Vdom.Node.t;
