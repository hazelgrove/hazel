open Util;
open Virtual_dom.Vdom;
open Haz3lcore;

let path_of_mold = (shape: Grout.shape): list(SvgUtil.Path.cmd) =>
  switch (shape) {
  | Convex => WebUtil.EmptyHole.path_convex
  | Concave => WebUtil.EmptyHole.path_concave
  };

/* One tuple argument, so the memo is keyed on both: memoizing the curried
   version cached only its partial application on the font metrics. Several
   entries per zoom level (code metrics plus the scaled chip metrics that
   QuiverDec passes, times two shapes), so a zoom change can evict. */
let view =
  Core.Memo.general(
    ~hashable=Core.Hashtbl.Hashable.poly,
    ~cache_size_bound=16,
    ((font_metrics: FontMetrics.t, shape: Grout.shape)) =>
    Node.create_svg(
      "svg",
      ~attrs=[
        Attr.classes(["empty-hole"]),
        Attr.create(
          "style",
          sprintf(
            "width: %fpx; height: %fpx;",
            font_metrics.col_width,
            font_metrics.col_width //font_metrics.row_height,
          ),
        ),
        Attr.create("viewBox", sprintf("%f %f %f %f", 0., 0.3, 1., 0.4)),
        Attr.create("preserveAspectRatio", "none"),
      ],
      [SvgUtil.Path.view(~attrs=[], path_of_mold(shape))],
    )
  );
