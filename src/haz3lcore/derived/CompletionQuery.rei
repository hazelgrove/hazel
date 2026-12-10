let fuses_empty: (Segment.t, string) => bool;
let chips_at_caret:
  (~seg: Segment.t=?, Zipper.t) => list(CanonicalCompletion.insertion);
let chip_at_caret:
  (~seg: Segment.t=?, Zipper.t) => option(CanonicalCompletion.insertion);
let accepts_right_hole: Zipper.t => bool;
let obligation_at_caret: Zipper.t => option(Util.Id.t);
let padding:
  (Zipper.t, CanonicalCompletion.delimiter_info) => (string, string);
let tab_text: (Zipper.t, CanonicalCompletion.insertion) => option(string);
let is_opener: CanonicalCompletion.insertion => bool;
let tab_action: (~seg: Segment.t=?, Zipper.t) => option(Action.t);
