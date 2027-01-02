/* Projector kinds shared between Grammar.re and ProjectorCore.re.
 * This module exists to break the dependency cycle between
 * the language and haz3lcore libraries. */

/* The different kinds of projector. New projector
 * types need to be registered here in order to be
 * able to create and update their instances */
[@deriving (show({ with_path: false }), sexp, yojson, eq, enumerate)]
type t =
  | Fold
  | Probe
  | Statics
  | Checkbox
  | Slider
  | SliderF
  | Card
  | Livelit
  | TextArea
  | Table
  | Csv
  | Keybinding
  | Color;

let livelit_projectors: list(t) = [
  Csv, /* Competes with Card for empty list */
  Card, /* Competes with Csv for empty list */
  Checkbox,
  Slider,
  SliderF,
  TextArea,
  Table,
  Card,
  Livelit,
  Keybinding,
  Color,
];

/* Refractors are like probes - additive decorations, not syntax-replacing */
let refractors: list(t) = [Probe, Statics];
let is_refractor = (kind: t) => List.mem(refractors, kind, ~equal);

/* What the cursor inspector and the explainer call it */
let label = (kind: t): string => "Projector (" ++ show(kind) ++ ")";

/* Whether it shows samples call by call, so that the sample focus (the
 * selected call) matters to it and it takes part in choosing that focus.
 * A type probe does not: its static types depend on no call, and its dynamic
 * type joins the samples of all of them. */
let shows_samples_per_call = (kind: t): bool =>
  switch (kind) {
  | Probe => true
  | Statics
  | Fold
  | Checkbox
  | Slider
  | SliderF
  | Card
  | Livelit
  | TextArea
  | Table
  | Csv
  | Keybinding
  | Color => false
  };

/* A friendly name for each projector. This is used
 * both for identifying a projector in the CSS and for
 * selecting projectors in the projector panel menu */
let name = (p: t): string =>
  switch (p) {
  | Fold => "fold"
  | Probe => "probe"
  | Statics => "statics"
  | Checkbox => "check"
  | Slider => "slider"
  | SliderF => "sliderf"
  | Card => "card"
  | Livelit => "livelit"
  | TextArea => "text"
  | Table => "table"
  | Csv => "csv"
  | Keybinding => "keybinding"
  | Color => "color"
  };

/* Inverse of `name`, derived from it and the enumerated `all` (built once)
 * so the two cannot drift — a new kind needs only a case in `name` above,
 * which the compiler already requires since that match is exhaustive. */
let by_name: list((string, t)) = List.map(~f=k => (name(k), k), all);

let of_name_opt = (p: string): option(t) =>
  List.Assoc.find(by_name, p, ~equal=String.equal);

/* Partial: callers must already know the name is a kind. */
let of_name = (p: string): t =>
  of_name_opt(p) |> Util.OptUtil.get_or_fail("Unknown projector kind");

let is_name = str => Option.is_some(of_name_opt(str));
