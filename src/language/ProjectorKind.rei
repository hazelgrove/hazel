[@deriving (show({with_path: false}), sexp, yojson, eq, enumerate)]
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
let livelit_projectors: list(t);
let refractors: list(t);
let is_refractor: t => bool;
let name: t => string;
let by_name: list((string, t));
let of_name_opt: string => option(t);
let of_name: string => t;
let is_name: string => bool;
