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
  | HTML
  | Keybinding
  | Color;
let livelit_projectors: list(t);
let menu_kinds: list(t);
let is_refractor: t => bool;
let shows_samples_per_call: t => bool;
let name: t => string;
let of_name_opt: string => option(t);
let of_name: string => t;
let is_name: string => bool;
