let point:
  (
    ~caret_witnesses: list((Id.t, (Id.t, int, int))),
    Measured.t,
    Zipper.t
  ) =>
  Util.Point.t;
/* Whether no ghost-marked atom precedes the caret; for tests. */
let no_ghost_before_caret:
  (
    ~caret_witnesses: list((Id.t, (Id.t, int, int))),
    ~ghost_marks: list((Id.t, option(int))),
    Measured.t,
    Segment.t,
    Zipper.t
  ) =>
  bool;
