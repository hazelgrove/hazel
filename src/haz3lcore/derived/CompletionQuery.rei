let chips_at_caret:
  (~root: Language.Sort.t=?, ~seg: Segment.t=?, Zipper.t) =>
  list(CanonicalCompletion.insertion);
let chip_at_caret:
  (~root: Language.Sort.t=?, ~seg: Segment.t=?, Zipper.t) =>
  option(CanonicalCompletion.insertion);
let accepts_right_hole: (~root: Language.Sort.t=?, Zipper.t) => bool;
let padding:
  (Zipper.t, CanonicalCompletion.delimiter_info) => (string, string);
let tab_text: (Zipper.t, CanonicalCompletion.insertion) => option(string);
let tab_action:
  (~root: Language.Sort.t=?, ~seg: Segment.t=?, Zipper.t) => option(Action.t);
