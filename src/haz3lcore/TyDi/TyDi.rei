let token_to_left: Zipper.t => option(string);
/* [seg]: the zipper's zip, when the caller has the frame's */
let suggest_witnesses:
  (~root: Sort.t, ~seg: Segment.t=?, Zipper.t) => list(TyDiSuggestion.t);
let get_unparsed_buffer: Zipper.t => option(Language.Token.t);
/* ~seg: the zipper's zip, when the caller has the frame's */
let set_buffer:
  (
    ~root: Sort.t,
    ~seg: Segment.t=?,
    ~ci: option(Language.Info.t),
    Zipper.t
  ) =>
  option(Zipper.t);

/* ~prefix: the caller keeps only suggestions starting with it, so the
 * expensive ones that cannot are not computed. */
let suggest:
  (
    ~root: Sort.t,
    ~seg: Segment.t=?,
    ~prefix: string=?,
    Language.Info.t,
    ZipperBase.t
  ) =>
  list(TyDiSuggestion.t);
