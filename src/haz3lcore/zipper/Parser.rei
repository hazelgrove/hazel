let segment_cache: ref(option((string, Segment.t)));
/* Clipboard preprocessing must retain indentation in text bodies,
   including fragments pasted at an existing comment's inner caret. */
let prepare_clipboard: (ZipperBase.t, string) => string;
let set_segment_cache: (option(Segment.t), string) => unit;
let boundary_merges: (string, Zipper.t) => bool;
/* What the pastes below leave is not settled: see Settle. */
let try_segment_paste: (string, Zipper.t) => option(Zipper.t);
/* Type the text. It is settled, also before if `was` is given: the settled code
   that `zipper_init` was made of. */
let to_zipper:
  (~root: Sort.t, ~was: Zipper.t=?, ~zipper_init: Zipper.t=?, string) =>
  option(Zipper.t);
/* Check if the zipper is at a "safe split point": top level with
   no incomplete tiles (empty backpack), caret between tokens,
   and we just inserted a whitespace char (ensuring we're at a real
   token boundary, not mid-identifier like 't' before 'type'). At a Mod
   root a member's definition follows its `let … =` at the top level, so
   only a member's `;` ends one there. */
let is_split_point: (~root: Sort.t, string, ZipperBase.t) => bool;
let to_segment: (string, ~root: Sort.t) => option(Segment.t);
let fast_paste:
  (string, Zipper.t, ~root: Sort.t) => Core.result(Zipper.t, string);
let can_splice_paste: (string, Zipper.t, ~root: Sort.t) => bool;
let splice_paste: (string, Zipper.t, ~root: Sort.t) => option(Zipper.t);
let to_term: (string, ~root: Sort.t) => option(Language.Exp.t);
