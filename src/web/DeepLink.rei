module Action = Haz3lcore.Action;
module Sidebar = SidebarModel.Settings;
let key: string => string;
let param: string => option(string);
let variant:
  (
    ~all: list('a),
    ~show: 'a => string,
    ~aliases: list((string, 'a))=?,
    string
  ) =>
  option('a);
let slide: unit => option(string);
let slide_index: list(string) => option(int);
let panel_aliases: list((string, Sidebar.panel));
type panel_request =
  | Closed
  | Open(Sidebar.panel);
let panel: unit => option(panel_request);
let settings: Settings.t => Settings.t;
let line_end: int;
let point: (~default_col: int, string) => option(Util.Point.t);
let span: string => option((Util.Point.t, Util.Point.t));
let action: unit => option(Action.t);
let slug: string => string;
let panel_key: Sidebar.panel => string;
let point_key: Util.Point.t => string;
let url:
  (
    ~slide: option(string),
    ~sidebar: SidebarModel.Settings.panel_state,
    ~span: option((Util.Point.t, Util.Point.t))
  ) =>
  string;
