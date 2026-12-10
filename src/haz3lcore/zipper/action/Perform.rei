[@deriving (show({with_path: false}), sexp, yojson, eq)]
type state = {
  zipper: Zipper.t,
  col_target: option(int),
};
let return:
  (Action.Failure.t, option(Zipper.t)) =>
  Util.Result.t(Zipper.t, Action.Failure.t);
let space_put_down_boundary: Zipper.t => Zipper.t;
let at_line_leading_whitespace: Zipper.t => bool;
let indent_join_run: Zipper.t => option((int, Util.Id.t));
let last_lb_in_seg: Segment.t => option(Util.Id.t);
let all_lbs_in_seg: Piece.segment => list(Util.Id.t);
let governing_lb: Zipper.t => option(Util.Id.t);
let adjust_indent: (Util.Direction.t, Zipper.t) => Zipper.t;
let reindent_zipper: Zipper.t => Zipper.t;
let go:
  (
    ~settings: Language.CoreSettings.t,
    ~statics: CachedStatics.t,
    ~syntax: CachedSyntax.t,
    ~root: Sort.t,
    Action.t,
    state
  ) =>
  Action.Result.t(Zipper.t);
