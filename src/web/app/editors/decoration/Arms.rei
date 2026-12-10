type path = list(Util.SvgUtil.Path.cmd);
type positioned_path = (Haz3lcore.Measured.Point.t, path);
type tile_data =
  list((Haz3lcore.Id.t, Haz3lcore.Mold.t, Haz3lcore.Measured.Shards.t));
let svg:
  (~font_metrics: FontMetrics.t, ~path_cls: list(string), positioned_path) =>
  Virtual_dom.Vdom.Node.t;
let shards_of_tiles: tile_data => list(Haz3lcore.Measured.Shards.shard);
let rep_tips:
  tile_data => (option(Util.Direction.t), option(Util.Direction.t));
let min_col:
  (
    ~first: Haz3lcore.Measured.Point.t,
    ~last: Haz3lcore.Measured.Point.t,
    ~rows: Haz3lcore.Measured.Rows.t
  ) =>
  int;
let apply_clip:
  (option(Haz3lcore.Measured.Point.t), Haz3lcore.Measured.Point.t) =>
  Haz3lcore.Measured.Point.t;
let m_horizontal:
  (
    ~hx: float,
    ~first: Haz3lcore.Measured.Point.t,
    ~last: Haz3lcore.Measured.Point.t
  ) =>
  path;
let hook: (float, int, int) => Util.SvgUtil.Path.cmd;
let l_horizontal:
  (
    ~hx: float,
    ~first: Haz3lcore.Measured.Point.t,
    ~last: Haz3lcore.Measured.Point.t
  ) =>
  path;
let r_horizontal:
  (
    ~hx: float,
    ~first: Haz3lcore.Measured.Point.t,
    ~last: Haz3lcore.Measured.Point.t
  ) =>
  path;
let base_path:
  (
    ~hx: float,
    ~min_col: int,
    ~first: Haz3lcore.Measured.Point.t,
    ~last: Haz3lcore.Measured.Point.t
  ) =>
  path;
let m_vertical:
  (
    ~hx: float,
    ~min_col: int,
    ~first: Haz3lcore.Measured.Point.t,
    ~last: Haz3lcore.Measured.Point.t
  ) =>
  path;
let r_vertical:
  (
    ~hx: float,
    ~min_col: int,
    ~first: Haz3lcore.Measured.Point.t,
    ~last: Haz3lcore.Measured.Point.t
  ) =>
  path;
let l_vertical:
  (
    ~flip: bool,
    ~hx: float,
    ~min_col: int,
    ~first: Haz3lcore.Measured.Point.t,
    ~last: Haz3lcore.Measured.Point.t
  ) =>
  path;
let inner_lines:
  (
    ~shard_rows: list(Haz3lcore.Measured.Shards.t),
    ~hx: float,
    ~min_col: int
  ) =>
  list(positioned_path);
let l_path:
  (
    ~flip: bool,
    ~min_col: int,
    ~last: Haz3lcore.Measured.Point.t,
    ~hx: float,
    ~first: Haz3lcore.Measured.Point.t
  ) =>
  option(positioned_path);
let r_path:
  (
    ~min_col: int,
    ~first: Haz3lcore.Measured.Point.t,
    ~hx: float,
    ~last: Haz3lcore.Measured.Point.t
  ) =>
  option(positioned_path);
let paths:
  (
    ~refine_sort: (Haz3lcore.Id.t, Haz3lcore.Sort.t) => Haz3lcore.Sort.t=?,
    tile_data,
    list(string),
    FontMetrics.t,
    Haz3lcore.Measured.Rows.t,
    (Haz3lcore.Measured.Point.t, Haz3lcore.Measured.Point.t)
  ) =>
  list(Virtual_dom.Vdom.Node.t);
let shards:
  (
    ~refine_sort: (Haz3lcore.Id.t, Haz3lcore.Sort.t) => Haz3lcore.Sort.t=?,
    ~attr: list(Virtual_dom.Vdom.Attr.t)=?,
    ~font_metrics: FontMetrics.t,
    ~base_clss: option(string),
    tile_data
  ) =>
  list(Virtual_dom.Vdom.Node.t);
let tiles_data:
  (
    ~term_data: Haz3lcore.TermData.t,
    ~terms: Haz3lcore.TermMap.t,
    ~measured: Haz3lcore.Measured.t,
    Haz3lcore.Tile.t
  ) =>
  list((Haz3lcore.Id.t, Haz3lcore.Mold.t, Haz3lcore.Measured.Shards.t));
let term:
  (
    ~refine_sort: (Haz3lcore.Id.t, Haz3lcore.Sort.t) => Haz3lcore.Sort.t=?,
    ~syntax: Haz3lcore.CachedSyntax.t,
    ~font_metrics: FontMetrics.t,
    ~clip_right: option(Haz3lcore.Measured.Point.t)=?,
    ~attr: list(Virtual_dom.Vdom.Attr.t)=?,
    Haz3lcore.Tile.t
  ) =>
  list(Virtual_dom.Vdom.Node.t);
let lazy_completion:
  Haz3lcore.Zipper.t =>
  Core.Lazy.t(Haz3lcore.CanonicalCompletion.completion_result);
let completion_clip:
  (
    ~syntax: Haz3lcore.CachedSyntax.t,
    ~completion: Core.Lazy.t(Haz3lcore.CanonicalCompletion.completion_result),
    Haz3lcore.Tile.t
  ) =>
  option(Haz3lcore.Measured.Point.t);
let term_range:
  (~syntax: Haz3lcore.CachedSyntax.t, Haz3lcore.Piece.t) =>
  option((Haz3lcore.Measured.Point.t, Haz3lcore.Measured.Point.t));
let simple_arm:
  (
    ~font_metrics: FontMetrics.t,
    ~rows: Haz3lcore.Measured.Rows.t,
    ~path_cls: list(string),
    (Haz3lcore.Measured.Point.t, Haz3lcore.Measured.Point.t)
  ) =>
  list(Virtual_dom.Vdom.Node.t);
module Errors: {
  let of_id:
    (
      ~refine_sort: (Haz3lcore.Id.t, Haz3lcore.Sort.t) => Haz3lcore.Sort.t=?,
      ~is_warning: bool=?,
      ~simple_indication: bool=?,
      ~font_metrics: FontMetrics.t,
      ~syntax: Haz3lcore.CachedSyntax.t,
      ~completion:
        Core.Lazy.t(Haz3lcore.CanonicalCompletion.completion_result),
      Haz3lcore.Id.t
    ) =>
    Util.WebUtil.Node.t;
  let of_ids:
    (
      ~refine_sort: (Haz3lcore.Id.t, Haz3lcore.Sort.t) => Haz3lcore.Sort.t=?,
      ~is_warning: bool=?,
      ~simple_indication: bool=?,
      ~font_metrics: FontMetrics.t,
      ~syntax: Haz3lcore.CachedSyntax.t,
      ~completion:
        Core.Lazy.t(Haz3lcore.CanonicalCompletion.completion_result),
      list(Haz3lcore.Id.t)
    ) =>
    Util.WebUtil.Node.t;
};
module Indicated: {
  let of_piece:
    (
      ~refine_sort: (Haz3lcore.Id.t, Haz3lcore.Sort.t) => Haz3lcore.Sort.t=?,
      ~font_metrics: FontMetrics.t,
      ~syntax: Haz3lcore.CachedSyntax.t,
      ~clip_right: option(Haz3lcore.Measured.Point.t)=?,
      Haz3lcore.Piece.t
    ) =>
    list(Util.WebUtil.Node.t);
  let indicated_piece:
    (
      ~refine_sort: (Haz3lcore.Id.t, Haz3lcore.Sort.t) => Haz3lcore.Sort.t=?,
      ~font_metrics: FontMetrics.t,
      ~syntax: Haz3lcore.CachedSyntax.t,
      ~completion:
        Core.Lazy.t(Haz3lcore.CanonicalCompletion.completion_result),
      Haz3lcore.Zipper.t
    ) =>
    list(Util.WebUtil.Node.t);
  let simple_indicated_arm:
    (
      ~refine_sort: (Haz3lcore.Id.t, Haz3lcore.Sort.t) => Haz3lcore.Sort.t=?,
      ~font_metrics: FontMetrics.t,
      ~syntax: Haz3lcore.CachedSyntax.t,
      Haz3lcore.Zipper.t
    ) =>
    list(Util.WebUtil.Node.t);
  let term:
    (
      ~refine_sort: (Haz3lcore.Id.t, Haz3lcore.Sort.t) => Haz3lcore.Sort.t=?,
      ~simple_indication: bool=?,
      ~font_metrics: FontMetrics.t,
      ~syntax: Haz3lcore.CachedSyntax.t,
      ~completion:
        Core.Lazy.t(Haz3lcore.CanonicalCompletion.completion_result),
      Haz3lcore.Zipper.t
    ) =>
    Util.WebUtil.Node.t;
};
module Refractors: {
  let refractor_arms:
    (
      ~id: Haz3lcore.Id.t,
      ~kind: Haz3lcore.ProjectorCore.Kind.t,
      ~syntax: Haz3lcore.CachedSyntax.t,
      ~completion:
        Core.Lazy.t(Haz3lcore.CanonicalCompletion.completion_result),
      ~font_metrics: FontMetrics.t,
      ~cls: string
    ) =>
    list(Virtual_dom.Vdom.Node.t);
  let of_zipper:
    (
      ~font_metrics: FontMetrics.t,
      ~syntax: Haz3lcore.CachedSyntax.t,
      ~completion:
        Core.Lazy.t(Haz3lcore.CanonicalCompletion.completion_result),
      Haz3lcore.Zipper.t
    ) =>
    list(Util.WebUtil.Node.t);
  let all:
    (
      ~font_metrics: FontMetrics.t,
      ~syntax: Haz3lcore.CachedSyntax.t,
      ~completion:
        Core.Lazy.t(Haz3lcore.CanonicalCompletion.completion_result),
      Haz3lcore.Zipper.t
    ) =>
    Util.WebUtil.Node.t;
};
