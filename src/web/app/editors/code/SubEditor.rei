module Target: {
  type selector =
    | NthTile(Haz3lcore.Label.t, int);
  let pp_selector: (Format.formatter, selector) => unit;
  let show_selector: selector => string;
  let selector_of_sexp: Sexp.t => selector;
  let sexp_of_selector: selector => Sexp.t;
  let selector_of_yojson: Yojson.Safe.t => selector;
  let yojson_of_selector: selector => Yojson.Safe.t;
  type bound =
    | Start
    | End
    | Before(selector)
    | BeforeOrEnd(selector)
    | After(selector);
  let pp_bound: (Format.formatter, bound) => unit;
  let show_bound: bound => string;
  let bound_of_sexp: Sexp.t => bound;
  let sexp_of_bound: bound => Sexp.t;
  let bound_of_yojson: Yojson.Safe.t => bound;
  let yojson_of_bound: bound => Yojson.Safe.t;
  type step =
    | IntoChild(int)
    | IntoSelected(selector, int);
  let pp_step: (Format.formatter, step) => unit;
  let show_step: step => string;
  let step_of_sexp: Sexp.t => step;
  let sexp_of_step: step => Sexp.t;
  let step_of_yojson: Yojson.Safe.t => step;
  let yojson_of_step: step => Yojson.Safe.t;
  type t = {
    anchor: Uuidm.t,
    steps: list(step),
    from: bound,
    until: bound,
  };
  let pp: (Format.formatter, t) => unit;
  let show: t => string;
  let t_of_sexp: Sexp.t => t;
  let sexp_of_t: t => Sexp.t;
  let t_of_yojson: Yojson.Safe.t => t;
  let yojson_of_t: t => Yojson.Safe.t;
  let nthTile: (Haz3lcore.Label.t, int) => selector;
  let of_splice: Uuidm.t => t;
  let child: (~anchor: Uuidm.t, int) => t;
  let until: (bound, t) => t;
  let from: (bound, t) => t;
  let descend: (selector, ~child: int, t) => t;
  let matches_selector: (selector, Haz3lcore.Base.piece) => bool;
  let find_selector_index: (selector, Haz3lcore.Base.segment) => option(int);
  let find_selected_tile:
    (selector, Haz3lcore.Base.segment) => option(Haz3lcore.Base.tile);
  let bound_index: (bound, Haz3lcore.Base.segment) => option(int);
  let slice:
    (Haz3lcore.Base.segment, ~from: bound, ~until: bound) =>
    option(Haz3lcore.Base.segment);
  let whole_content_id: t => option(Uuidm.t);
  type cursor =
    | AtTile(Haz3lcore.Base.tile)
    | AtSegment(Haz3lcore.Base.segment);
  let find_anchor: (Uuidm.t, Haz3lcore.Base.segment) => option(cursor);
  let apply_step: (cursor, step) => option(cursor);
  let resolve: (t, Haz3lcore.Base.segment) => option(Haz3lcore.Base.segment);
};
type t = {
  target: Target.t,
  splice: Haz3lcore.CachedSyntax.splice,
  origin: Util.Point.t,
  last: Util.Point.t,
};
let is_space_piece: Haz3lcore.Base.piece => bool;
let is_linebreak_piece: Haz3lcore.Base.piece => bool;
let trim_separators: Haz3lcore.Base.segment => Haz3lcore.Base.segment;
let extent:
  Haz3lcore.CachedSyntax.splice => option((Util.Point.t, Util.Point.t));
let mk: (Haz3lcore.Editor.Model.t, ~target: Target.t) => option(t);
let translate_goal: (t, Util.Point.t) => Util.Point.t;
let caret_in_splice: (t, Haz3lcore.ZipperBase.t) => bool;
let is_splice_frame: t => bool;
let reframe_action: (t, Haz3lcore.Action.t) => Haz3lcore.Action.t;
let owns_caret: (t, Haz3lcore.ZipperBase.t) => bool;
let caret_point: (t, Haz3lcore.ZipperBase.t) => option(Util.Point.t);
let caret_at_left: (t, Haz3lcore.ZipperBase.t) => bool;
let caret_at_right: (t, Haz3lcore.ZipperBase.t) => bool;
let confine_pre:
  (~target: Target.t, ~action: Haz3lcore.Action.t, Haz3lcore.Editor.Model.t) =>
  option(t);
let confine_post: (t, Haz3lcore.ZipperBase.t) => bool;
