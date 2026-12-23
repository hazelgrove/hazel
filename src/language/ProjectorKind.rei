[@deriving (show({ with_path: false }), sexp, yojson, eq, enumerate)]
type t =
  | Fold
  | Probe
  | Statics
  | Player
  | Checkbox
  | Slider
  | SliderF
  | Knob
  | Card
  | Livelit
  | TextArea
  | Table
  | Csv
  | NotePicker
  | RhythmGrid
  | XYPad
  | SamplePicker
  | ScalePicker
  | Keybinding
  | Color;
let livelit_projectors: list(t);
let is_refractor: t => bool;
let name: t => string;
let of_name_opt: string => option(t);
let of_name: string => t;
let is_name: string => bool;
