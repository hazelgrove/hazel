let governing_lb: Zipper.t => option(Id.t);
let snapshot_seg: (~enabled: bool, Segment.t) => option(Id.Map.t(unit));
let snapshot: (~enabled: bool, Zipper.t) => option(Id.Map.t(unit));
/* An inner caret in a comment whose rows moved stays on its character */
let keep_inner_caret: (~before: ZipperBase.t, ZipperBase.t) => ZipperBase.t;
/* Re-indenting moves rows: carry each multiline comment's continuation
   rows along with the row its `#` is on (Indentation.follow_comments) */
let apply_targets: (~full: Segment.t, Id.Map.t(int), Zipper.t) => Zipper.t;
let follow_comments: (~before: Segment.t, ZipperBase.t) => ZipperBase.t;
let snapshot_pieces: (~enabled: bool, Zipper.t) => option(Id.Map.t(unit));
let follow_pasted_comments: (~before: Zipper.t, ZipperBase.t) => ZipperBase.t;
let go_with_seg:
  (
    ~before: option(Id.Map.t(unit)),
    ~before_pieces: option(Id.Map.t(unit)),
    ~full: Segment.t,
    ~levels: Lazy.t(Id.Map.t(int)),
    ~leading: Id.Map.t(int),
    Zipper.t
  ) =>
  Zipper.t;
let go:
  (
    ~root: Sort.t=?,
    ~before: option(Id.Map.t(unit)),
    ~before_pieces: option(Id.Map.t(unit))=?,
    Zipper.t
  ) =>
  Zipper.t;
