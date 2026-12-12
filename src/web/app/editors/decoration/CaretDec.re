open Util;
open WebUtil;

module Profile = {
  type t = {
    side: Direction.t,
    origin: Point.t,
    shape: option(Direction.t),
  };
};

let caret_width = 0.2; /* Width of editor caret */

/* The straight top edge, in character units. Decorations joining the
   caret must use this edge, including its indication-side offset. */
let top_edge = (side, shape): (float, float) => (
  -. (ShardDec.shape_adjust(side, shape) +. 0.5 *. caret_width),
  caret_width,
);

let caret_base_path = (side, shape): list(SvgUtil.Path.cmd) => {
  let (left, width) = top_edge(side, shape);
  ShardDec.chonky_path_base((shape, shape), -. left, width, 0.);
};

let main =
    (
      ~font_metrics: FontMetrics.t,
      ~profile as {shape, side, origin}: Profile.t,
    ) =>
  DecUtil.code_svg(
    ~font_metrics,
    ~origin,
    ~id="caret",
    /* the row this caret is on, for CaretReveal, which reads it off the
       node it measures instead of the caret's DOM rect */
    ~attr=[
      Attr.create(CaretReveal.row_attr, string_of_int(origin.row)),
      Attr.create(
        CaretReveal.row_height_attr,
        Printf.sprintf("%.17g", font_metrics.row_height),
      ),
    ],
    ~base_cls=["blink"],
    ~path_cls=["caret-path"],
    /* A smaller scale causes scroll-to-caret issues */
    ~scale=1.0,
    /* Make caret as tall as shard + shard's shadow */
    ~height_fudge=ShardDec.shadow_dy *. font_metrics.row_height,
    caret_base_path(side, shape),
  );

let side_of = (z: Haz3lcore.Zipper.t): Direction.t => {
  Haz3lcore.(
    switch (Indicated.for_decoration(z)) {
    | _
        when
          !Selection.is_empty(z.selection)
          && !Selection.is_buffer(z.selection) =>
      z.selection.focus
    | Some({side, _}) => Direction.toggle(side)
    | _ => Right
    }
  );
};

let view =
    (
      ~measured: Haz3lcore.Measured.t,
      ~font_metrics: FontMetrics.t,
      z: Haz3lcore.Zipper.t,
    )
    : Node.t => {
  open Haz3lcore;
  let side = side_of(z);
  let origin = Zipper.Caret.point(measured, z);
  main(
    ~font_metrics,
    ~profile={
      side,
      origin,
      shape: Zipper.Caret.direction(z),
    },
  );
};
