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
   the blank before; the last is what is left. With [max_uncut], the sum of the
   squared step counts of all stretches, including the last, must fit
   one stretch of [max_uncut] steps. An inner cut starts a stretch, but
   until its opener changes, only cuts at that same opener start another.
   A batch inside quotes or a comment takes one step. */
let to_pieces:
  (~min_segment_size: int=?, ~max_uncut: int=?, string, ~root: Sort.t) =>
  option(list(Segment.t));
/* The segment of [to_zipper(string)], up to ids, computed piece by piece. */
let to_segment:
  (~min_segment_size: int=?, ~max_uncut: int=?, string, ~root: Sort.t) =>
  option(Segment.t);
/* For tests. One entry per batch consumed by the unrestricted reader.
   None for no split, Some([]) for a top-level split, otherwise the
   opener ids of all the cuts still set aside at that split. */
let read_steps:
  (~min_segment_size: int, string, ~root: Sort.t) =>
  option(list(option(list(Util.Id.t))));
/* Preserve the reason when reporting a refused edit to the assistant. */
type read_error =
  | Budget_exceeded
  | Typing_failed;
let to_segment_result:
  (~min_segment_size: int=?, ~max_uncut: int=?, string, ~root: Sort.t) =>
  Core.result(Segment.t, read_error);
let fast_paste:
  (string, Zipper.t, ~root: Sort.t) => Core.result(Zipper.t, string);
let can_splice_paste: (string, Zipper.t, ~root: Sort.t) => bool;
let splice_paste: (string, Zipper.t, ~root: Sort.t) => option(Zipper.t);
let to_term: (string, ~root: Sort.t) => option(Language.Exp.t);
