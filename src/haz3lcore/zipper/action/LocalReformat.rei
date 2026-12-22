let snapshot: (~enabled: bool, Zipper.t) => option(Id.Map.t(unit));
/* Smallest indent over all linebreaks, at any depth */
let min_indent: Segment.t => option(int);
/* Move every line by the given number of columns */
let shift: (int, Segment.t) => Segment.t;
/* The indent of each linebreak, at any depth, in order */
let collect_lb_indents: Segment.t => list((Id.t, int));
/* Give each listed linebreak its indent; the others keep theirs */
let set_lb_indents: (Id.Map.t(int), Segment.t) => Segment.t;
/* An inner caret in a comment whose rows moved stays on its character */
let keep_inner_caret: (~before: ZipperBase.t, ZipperBase.t) => ZipperBase.t;
/* Re-indenting moves rows: carry each multiline comment's continuation
   rows along with the row its `#` is on (Indentation.follow_comments) */
let follow_comments: (~before: ZipperBase.t, ZipperBase.t) => ZipperBase.t;
type child_plan =
  | Fix
  | Shift(int)
  | Leave;
let snapshot_pieces: (~enabled: bool, Zipper.t) => option(Id.Map.t(unit));
/* Pasted text holds its comments' continuation rows in the clipboard's
   frame, where the first pasted row starts at column 0: a new comment
   landing on that row moves by the column the paste started at */
let follow_pasted_comments:
  (~before_pieces: option(Id.Map.t(unit)), ZipperBase.t) => ZipperBase.t;
let go_region:
  (~before_pieces: option(Id.Map.t(unit)), Zipper.t) => Zipper.t;
let go: (~before: option(Id.Map.t(unit)), Zipper.t) => Zipper.t;
let around:
  (~enabled: bool, Zipper.t, Zipper.t => option(Zipper.t)) =>
  option(Zipper.t);
let around_res:
  (~enabled: bool, Zipper.t, Zipper.t => Core.result(Zipper.t, 'e)) =>
  Core.result(Zipper.t, 'e);
