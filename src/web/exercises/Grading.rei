[@deriving (show({ with_path: false }), sexp, yojson)]
type percentage = float;
[@deriving (show({ with_path: false }), sexp, yojson)]
type points = float;
[@deriving (show({ with_path: false }), sexp, yojson)]
type score = (points, points);
let score_of_percent: (float, int) => (float, float);
let score_view: ((points, points)) => Virtual_dom.Vdom.Node.t;
let pending_score_view: unit => Virtual_dom.Vdom.Node.t;
let percentage_view: percentage => Virtual_dom.Vdom.Node.t;
let with_hints:
  (~default: string, list(string), option(Language.TestResults.t)) =>
  list((Language.TestStatus.t, string));
let fraction_passed: (~passed: int, ~total: int) => percentage;
