/* A link that says where to land, read once at load. See DeepLink.re for
   the query parameters. */

[@deriving (show({ with_path: false }), sexp, yojson)]
type target =
  | Documentation(string)
  | Scratchpad({
      name: string,
      text: string,
    });

[@deriving (show({ with_path: false }), sexp, yojson)]
type position =
  | Caret(Util.Point.t)
  | Select({
      from: Util.Point.t,
      to_: Util.Point.t,
    });

[@deriving (show({ with_path: false }), sexp, yojson)]
type place = {
  target,
  position: option(position),
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type panel_request =
  | Closed
  | Open(SidebarModel.Settings.panel);

[@deriving (show({ with_path: false }), sexp, yojson)]
type request = {
  place: option(place),
  panel: option(panel_request),
};

let none: request;
let line_end: int;
let parse: (string => option(string)) => request;
let current: unit => request;
let landed: (~slide: option(string), request) => request;
let slide_index: (~slide: string, list(string)) => option(int);
let settings: (request, Settings.Model.t) => Settings.Model.t;
let action: request => option(Haz3lcore.Action.t);
let slug: string => string;
let to_params: request => list((string, string));
let url: request => string;
let position_of_span: ((Util.Point.t, Util.Point.t)) => position;
let position_of_zipper: (Haz3lcore.Measured.t, Haz3lcore.Zipper.t) => position;
