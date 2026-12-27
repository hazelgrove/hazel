/* The segment to complete for [z]: the syntax's own when it was zipped
   from [z] (CachedSyntax.semantic_source), so a frame's completions read
   the same pieces and share CanonicalCompletion's memo */
let engine_seg: (~syntax: CachedSyntax.t=?, Zipper.t) => Segment.t;
let chips_at_caret:
  (~root: Sort.t, ~seg: Segment.t=?, Zipper.t) =>
  list(CanonicalCompletion.insertion);
let chip_at_caret:
  (~root: Sort.t, ~seg: Segment.t=?, Zipper.t) =>
  option(CanonicalCompletion.insertion);
let accepts_right_hole: (~root: Sort.t, ~seg: Segment.t=?, Zipper.t) => bool;
let padding:
  (Zipper.t, CanonicalCompletion.delimiter_info) => (string, string);
let tab_text: (Zipper.t, CanonicalCompletion.insertion) => option(string);
let tab_action:
  (~root: Sort.t, ~seg: Segment.t=?, Zipper.t) => option(Action.t);

let chip_at_site:
  (~root: Sort.t, ~source: Segment.t, (Util.Direction.t, Util.Id.t)) =>
  option(CanonicalCompletion.insertion);
