let segment_cache: ref(option((string, Segment.t)));
/* Clipboard preprocessing must retain indentation in text bodies,
   including fragments pasted at an existing comment's inner caret. */
let prepare_clipboard: (ZipperBase.t, string) => string;
let set_segment_cache: (option(Segment.t), string) => unit;
let boundary_merges: (string, Zipper.t) => bool;
let try_segment_paste: (string, Zipper.t, ~root: Sort.t) => option(Zipper.t);
let to_zipper:
  (~root: Sort.t, ~zipper_init: Zipper.t=?, string) => option(Zipper.t);
/* Whether [to_segment] may cut its text at the caret, given the character
   just inserted: it is whitespace at the top level, and the last tile is
   complete and expects an operand of the root sort (`in`, or an infix such
   as `;` or `+`). What follows then parses alone as it would in place. */
let is_split_point: (~root: Sort.t, string, ZipperBase.t) => bool;
let to_segment: (string, ~root: Sort.t) => option(Segment.t);
let fast_paste:
  (string, Zipper.t, ~root: Sort.t) => Core.result(Zipper.t, string);
let can_splice_paste: (string, Zipper.t, ~root: Sort.t) => bool;
let splice_paste: (string, Zipper.t, ~root: Sort.t) => option(Zipper.t);
let to_term: (string, ~root: Sort.t) => option(Language.Exp.t);
