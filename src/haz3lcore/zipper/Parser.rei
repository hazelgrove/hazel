let segment_cache: ref(option((string, Segment.t)));
/* Clipboard preprocessing must retain indentation in text bodies,
   including fragments pasted at an existing comment's inner caret. */
let prepare_clipboard: (ZipperBase.t, string) => string;
let set_segment_cache: (option(Segment.t), string) => unit;
/* Check quotes and, by default, brackets when deciding whether to splice. */
let has_balanced_delimiters: (~brackets: bool=?, string) => bool;
let boundary_merges: (string, Zipper.t) => bool;
/* The keys to type at once, and those after them: a pasted name before existing
   code is typed whole, as is more of a string, a comment or a quoted label.
   When loading, stop a name before a trigger touching it. */
let next_keys:
  (~loading: bool, Zipper.t, list(string)) => (list(string), list(string));
/* Whether the next of these keys is to be typed apart from what is before it. It
   is after the end of an operand that it would go on with: a quote after a closed
   string opens the next one. And in a file, so is a trigger after a name. */
let is_apart: (~loading: bool, ~last: string, Zipper.t, list(string)) => bool;
/* What the pastes below leave is not settled: see Settle. */
let try_segment_paste: (string, Zipper.t, ~root: Sort.t) => option(Zipper.t);
/* Type the text. It is settled, also before if `was` is given: the settled code
   that `zipper_init` was made of. When continuing a read, `last` is the previous key. */
let to_zipper:
  (
    ~root: Sort.t,
    ~loading: bool=?,
    ~was: Zipper.t=?,
    ~zipper_init: Zipper.t=?,
    ~last: string=?,
    string
  ) =>
  option(Zipper.t);
/* The settled pieces at the left of a zipper that has just read a blank, which
   nothing read later depends on or changes, and the zipper without them. None
   if there are none. */
let split_settled:
  (~root: Sort.t, Zipper.t) => option((Segment.t, Zipper.t));
/* The pieces [to_segment] reads, in order. Each ends at the last settled place
   at a blank, at least [min_segment_size] characters (100 by default) after
   the blank before; the last is what is left. */
let to_pieces:
  (~min_segment_size: int=?, string, ~root: Sort.t) =>
  option(list(Segment.t));
/* The segment of [to_zipper(string)], up to ids, computed piece by piece and
   regrouted as a whole: that can move a hole at the very end. */
let to_segment:
  (~min_segment_size: int=?, string, ~root: Sort.t) => option(Segment.t);

/* Only the assistant's fallback is limited. Tests can set a smaller
   limit and observe work at the boundaries of actual typing steps. */
let recovery_limit: int;
type read_error =
  | Budget_exceeded
  | Typing_failed;
let recover:
  (~limit: int=?, ~observe: int => unit=?, string, ~root: Sort.t) =>
  Core.result((Segment.t, Refractors.RefractorList.t), read_error);
let fast_paste:
  (string, Zipper.t, ~root: Sort.t) => Core.result(Zipper.t, string);
let can_splice_paste: (string, Zipper.t, ~root: Sort.t) => bool;
/* Put the pieces and their manual probes into the surrounding code. */
let splice_read: (Segment.t, Refractors.RefractorList.t, Zipper.t) => Zipper.t;
let splice_paste: (string, Zipper.t, ~root: Sort.t) => option(Zipper.t);
let to_term: (string, ~root: Sort.t) => option(Language.Exp.t);
