type insertion = CanonicalCompletion.insertion;
let caret_left_atom: Zipper.t => option((Util.Id.t, int));
let is_pure_witness: insertion => bool;
let chips_among: (Zipper.t, list(insertion)) => list(insertion);
let chips_owned: (Zipper.t, list(insertion)) => list(insertion);
let chip_among: (Zipper.t, list(insertion)) => option(insertion);
let tab_chip: (Zipper.t, list(insertion)) => option(insertion);
let chips_displayed:
  (~ghosted: list(insertion), list(insertion)) => list(insertion);
let padding:
  (Zipper.t, CanonicalCompletion.delimiter_info) => (string, string);
let tab_text: (Zipper.t, insertion) => option(string);
let tab_action: (Zipper.t, list(insertion)) => option(Action.t);
let chip_at_caret: (~seg: Segment.t=?, Zipper.t) => option(insertion);
let accepts_right_hole: Zipper.t => bool;
