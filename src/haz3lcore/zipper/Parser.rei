let segment_cache: ref(option((string, Segment.t)));
/* Clipboard preprocessing must retain indentation in text bodies,
   including fragments pasted at an existing comment's inner caret. */
let prepare_clipboard: (ZipperBase.t, string) => string;
let set_segment_cache: (option(Segment.t), string) => unit;
let boundary_merges: (string, Zipper.t) => bool;
/* What the pastes below leave is not settled: see Settle. */
let try_segment_paste: (string, Zipper.t, ~root: Sort.t) => option(Zipper.t);
/* Type the text. It is settled, also before if `was` is given: the settled code
   that `zipper_init` was made of. */
let to_zipper:
  (~root: Sort.t, ~was: Zipper.t=?, ~zipper_init: Zipper.t=?, string) =>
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
/* The segment of [to_zipper(string)], up to ids, computed piece by piece. */
let to_segment:
  (~min_segment_size: int=?, string, ~root: Sort.t) => option(Segment.t);

/* The assistant's linear preflight estimate in calls. Only recovery is
   limited. Observe each actual key batch, including retries, in tests. */
let recovery_limit: float;
let recovery_cost: (~root: Sort.t, string) => float;
type read_error =
  | Budget_exceeded
  | Typing_failed;
let recover:
  (~observe: Zipper.t => unit=?, string, ~root: Sort.t) =>
  Core.result((Segment.t, Refractors.RefractorList.t), read_error);
let fast_paste:
  (string, Zipper.t, ~root: Sort.t) => Core.result(Zipper.t, string);
let can_splice_paste: (string, Zipper.t, ~root: Sort.t) => bool;
let splice_paste: (string, Zipper.t, ~root: Sort.t) => option(Zipper.t);
let to_term: (string, ~root: Sort.t) => option(Language.Exp.t);
