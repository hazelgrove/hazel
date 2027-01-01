open Util;
open Util.WebUtil;
open Haz3lcore;

let shard_svg =
    (
      ~start_shape: ShardDec.tip,
      measurement: Measured.measurement,
      p: Piece.t,
    )
    : (Measured.measurement, (ShardDec.tip, ShardDec.tip)) => (
  measurement,
  switch (p) {
  | Tile(t) => t |> Tile.shapes |> ShardDec.tips_of_shapes
  | Grout(g) => g |> Grout.shapes |> ShardDec.tips_of_shapes
  | Secondary(_) => (
      Option.map(
        ~f=
          (s: Nib.Shape.t) =>
            switch (s) {
            | Concave(_) => Nib.Shape.Convex
            | Convex => Nib.Shape.Concave(0)
            },
        start_shape,
      ),
      None,
    )
  | Projector(p) => p |> Piece.projector_shapes |> ShardDec.tips_of_shapes
  },
);

let multiline_shard =
    (
      num_lb: int,
      { origin, last }: Measured.measurement,
      tips: (option(Nib.Shape.t), option(Nib.Shape.t)),
    ) =>
  List.init(num_lb + 1, ~f=i =>
    [
      Some((
        Measured.{
          origin: {
            row: origin.row + i,
            col: origin.col,
          },
          last: {
            row: origin.row + i,
            col: last.col,
          },
        },
        (i == 0 ? fst(tips) : None, i == num_lb ? snd(tips) : None),
      )),
      None,
    ]
  )
  |> List.concat;

/* What a row item is: content (tiles, grout, projectors, comments),
 * whitespace, or the linebreak ending the row (a zero-width mark, so
 * empty rows have a position) */
type item =
  | Content
  | Space
  | Linebreak;

/* A row to draw, or a blank row (whitespace only, or empty) inside the
 * segment, whose extent comes from the rows around it */
type row =
  | Drawn(Measured.measurement, (ShardDec.tip, ShardDec.tip))
  | Blank(int);

/* Traverse a segment computing per-row measurement and tip data.
 * We divide/partition the shards into linebreak-separated segments,
 * then combine the measurements and shapes of the first and last
 * shard of each segment. Ideally we could just get this info from
 * the row measurements, but we have no current way of figuring out
 * shapes for whitespace without traversing */
/* Continuation rows (rows after a linebreak) skip leading whitespace,
 * so backings hug code instead of painting indentation. Whitespace
 * only (a multiline comment's indentation counts) — comments are
 * Secondary too and stay. The first row is never
 * trimmed: its left edge is the segment start. A blank row between the
 * first row and the last one with anything on it is left as Blank, for
 * bridge to give it an extent. Whitespace has no nibs of its own, so an
 * edge made of whitespace is straight; the segment's start and the end of
 * its last drawn row keep their tips. */
let segment_rows =
    (
      ~measured: Measured.t,
      ~shape_map: ProjectorCore.Shape.Map.t,
      ~shape_init: ShardDec.tip,
      segment: Segment.t,
    )
    : list(row) => {
  let find_g = Measured.find_g(~msg="Highlight.of_piece", _, measured);
  let find_w = Measured.find_w(~msg="Highlight.of_piece", _, measured);
  let rec of_piece =
          (start_shape: ShardDec.tip, p: Piece.t)
          : (
              ShardDec.tip,
              list(
                option(
                  (
                    (Measured.measurement, (ShardDec.tip, ShardDec.tip)),
                    item,
                  ),
                ),
              ),
            ) => {
    let tag = item => Option.map(~f=x => (x, item));
    let shard_data =
      switch (p) {
      | _ when !Measured.is_laid_out(p, measured) =>
        of_hidden(~start_shape, p)
      | Tile(t) => of_tile(~start_shape, t)
      | Projector(p) => of_projector(~start_shape, p)
      | Grout(g) => [
          Some(shard_svg(~start_shape, find_g(g), p)) |> tag(Content),
        ]
      | Secondary(w) when Secondary.is_linebreak(w) =>
        switch (Id.Map.find(measured.secondary, w.id)) {
        | Some({ origin, _ }) => [
            Some((
              (
                Measured.{
                  origin,
                  last: origin,
                },
                (None, None),
              ),
              Linebreak,
            )),
            None,
          ]
        | None => [None]
        }
      | Secondary(w)
          when String.contains(Secondary.get_string(w.content), '\n') =>
        let token = Secondary.get_string(w.content);
        let m = find_w(w);
        let lines = String.split(token, ~on='\n');
        let span = (origin, cols, item) =>
          Some((
            Measured.{
              origin,
              last: Point.add(origin, Point.mk(~row=0, ~col=cols)),
            },
            (None, None),
          ))
          |> tag(item);
        let (_, shards) =
          List.fold_mapi(
            lines,
            ~init=0,
            ~f=(i, count, line) => {
              let origin = Measured.point_in_token(m, token, count);
              let cols = Token.columns(line);
              let indent =
                i == 0
                  ? 0
                  : String.length(line)
                    - String.length(
                        String.lstrip(~drop=Char.equal(' '), line),
                      );
              (
                count + Token.length(line) + 1,
                if (indent == String.length(line) && i > 0) {
                  [span(origin, cols, Space)];
                } else if (indent == 0) {
                  [span(origin, cols, Content)];
                } else {
                  [
                    span(origin, indent, Space),
                    span(
                      Point.add(origin, Point.mk(~row=0, ~col=indent)),
                      cols - indent,
                      Content,
                    ),
                  ];
                },
              );
            },
          );
        ListUtil.interleave(
          shards,
          List.init(List.length(lines) - 1, ~f=_ => [None]),
        )
        |> List.concat;
      | Secondary(w) => [
          Some((
            find_w(w),
            (start_shape |> Option.map(~f=Nib.Shape.flip), start_shape),
          ))
          |> tag(
               switch (w.content) {
               | Whitespace(_) => Space
               | Comment(_) => Content
               },
             ),
        ]
      };
    let next_start_shape =
      switch (Piece.nibs(p)) {
      | None => start_shape
      | Some((_, { shape, _ })) => Some(shape)
      };
    (next_start_shape, shard_data);
  }
  and of_hidden = (~start_shape, p: Piece.t): list(option(_)) =>
    Measured.shown_id(Piece.id(p), measured)
    |> Option.bind(~f=Id.Map.find(measured.projectors))
    |> Option.map(~f=m => Some((shard_svg(~start_shape, m, p), Content)))
    |> Option.to_list
  and of_tile = (~start_shape, t: Tile.t): list(option(_)) =>
    switch (Id.Map.find(measured.tiles, t.id)) {
    | None => []
    | Some(shards) => of_measured_tile(~start_shape, t, shards)
    }
  and of_measured_tile = (~start_shape, t: Tile.t, shards): list(option(_)) => {
    let tile_shards =
      shards
      |> List.filter_map(~f=((i, m)) =>
           List.mem(t.shards, i, ~equal=Int.equal) ? Some((i, m)) : None
         )
      |> List.map(~f=((index, m)) => {
           let token = Tile.token(t, index);
           let shard = Tile.shard_of(t, index);
           switch (StringUtil.num_linebreaks(token)) {
           | 0 => [
               Some(shard_svg(~start_shape, m, Tile(shard)))
               |> Option.map(~f=x => (x, Content)),
             ]
           | num_lb =>
             multiline_shard(num_lb, m, (Some(Convex), Some(Convex)))
             |> List.map(~f=Option.map(~f=x => (x, Content)))
           };
         });
    let shape_at = index =>
      Some(snd(Mold.nibs(~index, Tile.mold(t))).shape);
    let children_shards =
      t.children |> List.mapi(~f=index => of_segment(shape_at(index)));
    if (List.length(tile_shards) != List.length(children_shards) + 1) {
      failwith(
        "Highlight.of_tile: shard mismatch:"
        ++ "tile: "
        ++ Tile.show(t)
        ++ "tile_Shards:"
        ++ string_of_int(List.length(tile_shards))
        ++ ", children_Shards:"
        ++ string_of_int(List.length(children_shards)),
      );
    };
    ListUtil.interleave(tile_shards, children_shards) |> List.concat;
  }
  and of_projector = (~start_shape, p: Base.projector): list(option(_)) =>
    switch (Measured.find_pr_opt(p, measured)) {
    | None => failwith("Highlight.of_projector: missing measurement")
    | Some(_m) =>
      let shape = ProjectorCore.Shape.Map.lookup(p.id, shape_map);
      /* Handling this internal to ProjectorsView at the moment because the
       * commented-out strategy doesn't work well, since the inserted str8-
       * edged lines vertical edge placement doesn't account for whether
       * the initial/final rows begin/end as concave/convex, and hence are
       * of slightly different lengths than is desirable */
      let num_lb =
        switch (shape.vertical) {
        | Inline => 0
        | Tab(num_lbs) => num_lbs
        | Block(num_lbs) => num_lbs
        };
      if (num_lb == 0) {
        [
          Some((
            shard_svg(
              ~start_shape,
              Measured.find_pr(p, measured),
              Projector(p),
            ),
            Content,
          )),
        ];
      } else {
        List.init(num_lb + 1, ~f=_ => None);
      };
    }
  and of_segment =
      (start_shape: ShardDec.tip, seg: Segment.t): list(option(_)) =>
    seg |> List.fold_map(~f=of_piece, ~init=start_shape) |> snd |> List.concat;
  let is_space =
    fun
    | Space => true
    | Content
    | Linebreak => false;
  /* Each row with its items other than the linebreak ending it */
  let rows =
    of_segment(shape_init, segment)
    |> ListUtil.split_at_nones
    |> List.map(~f=row =>
         (
           row,
           List.filter(
             ~f=
               ((_, item)) =>
                 switch (item) {
                 | Linebreak => false
                 | Content
                 | Space => true
                 },
             row,
           ),
         )
       );
  /* The first and last rows with anything to draw: a segment starting or
     ending in a linebreak has an empty row there, which must not make the
     row next to it interior */
  let has_items = ((_, items)) => !List.is_empty(items);
  let first_row =
    List.findi(rows, ~f=(_, row) => has_items(row))
    |> Option.value_map(~default=0, ~f=fst);
  let last_row =
    List.foldi(rows, ~init=0, ~f=(i, last, row) =>
      has_items(row) ? i : last
    );
  rows
  |> List.filter_mapi(~f=(i, (row, items)) => {
       let blank = List.for_all(~f=((_, item)) => is_space(item), items);
       let trimmed =
         i > 0 && !blank
           ? List.drop_while(~f=((_, item)) => is_space(item), items)
           : items;
       switch (row, trimmed) {
       | ([((m: Measured.measurement, _), _), ..._], _)
           when blank && i > first_row && i < last_row =>
         Some(Blank(m.origin.row))
       | (_, [((m1, (l, _)), l_item), ..._] as items) =>
         let ((m2, (_, r)), r_item) = List.last_exn(items);
         Some(
           Drawn(
             Measured.{
               origin: m1.origin,
               last: m2.last,
             },
             (
               i > 0 && is_space(l_item) ? None : l,
               i < last_row && is_space(r_item) ? None : r,
             ),
           ),
         );
       | (_, []) => None
       };
     });
};

/* Give each blank row its extent from the drawn rows around it: the
 * overlap of the nearest drawn rows above and below, or the span of both
 * if they don't overlap, so the backing stays continuous. A blank row
 * missing a drawn row above or below is dropped */
let bridge =
    (rows: list(row))
    : list((Measured.measurement, (ShardDec.tip, ShardDec.tip))) => {
  let drawn =
    List.filter_map(
      ~f=
        fun
        | Drawn(m, _) => Some(m)
        | Blank(_) => None,
      rows,
    );
  let extent = (row: int): option(Measured.measurement) => {
    let above =
      drawn
      |> List.filter(~f=(m: Measured.measurement) => m.origin.row < row)
      |> List.last;
    let below =
      List.find(~f=(m: Measured.measurement) => m.origin.row > row, drawn);
    switch (above, below) {
    | (Some(a), Some(b)) =>
      let (l, r) = (
        max(a.origin.col, b.origin.col),
        min(a.last.col, b.last.col),
      );
      let (l, r) =
        l < r
          ? (l, r)
          : (min(a.origin.col, b.origin.col), max(a.last.col, b.last.col));
      Some(
        Measured.{
          origin: {
            row,
            col: l,
          },
          last: {
            row,
            col: r,
          },
        },
      );
    | (None, _)
    | (_, None) => None
    };
  };
  List.filter_map(
    ~f=
      fun
      | Drawn(m, tips) => Some((m, tips))
      | Blank(row) => extent(row) |> Option.map(~f=m => (m, (None, None))),
    rows,
  );
};

/* A segment's rows, blank rows bridged */
let rows_of_segment = (~measured, ~shape_map, ~shape_init, segment) =>
  segment_rows(~measured, ~shape_map, ~shape_init, segment) |> bridge;

/* --- Unified outline path construction ---
 *
 * Instead of drawing one SVG per row (which gives per-row outlines when
 * stroked), we trace a single path around the exterior of all connected
 * rows, eliminating shared interior edges. The path preserves chevron
 * nib shapes on every row's left and right edges. */

type row_data = {
  row_num: int,
  left_col: int,
  right_col: int,
  left_tip: option(Direction.t),
  right_tip: option(Direction.t),
};

let row_data_of =
    (measurement: Measured.measurement, tips: (ShardDec.tip, ShardDec.tip))
    : row_data => {
  let (l, r) = tips;
  {
    row_num: measurement.origin.row,
    left_col: measurement.origin.col,
    right_col: measurement.last.col,
    left_tip: Option.map(~f=Nib.Shape.direction_of(Left), l),
    right_tip: Option.map(~f=Nib.Shape.direction_of(Right), r),
  };
};

let left_x = (row: row_data): float =>
  float_of_int(row.left_col) -. ShardDec.shape_adjust(Left, row.left_tip);

let right_x = (row: row_data): float =>
  float_of_int(row.right_col) -. ShardDec.shape_adjust(Right, row.right_tip);

/* Group rows into connected components (consecutive row_num values) */
let group_consecutive = (rows: list(row_data)): list(list(row_data)) => {
  let rec go =
          (acc_group: list(row_data), acc_groups, remaining)
          : list(list(row_data)) =>
    switch (remaining) {
    | [] =>
      switch (acc_group) {
      | [] => List.rev(acc_groups)
      | _ => List.rev([List.rev(acc_group), ...acc_groups])
      }
    | [row, ...rest] =>
      switch (acc_group) {
      | [] => go([row], acc_groups, rest)
      | [prev, ..._] =>
        if (row.row_num == prev.row_num + 1) {
          go([row, ...acc_group], acc_groups, rest);
        } else {
          go([row], [List.rev(acc_group), ...acc_groups], rest);
        }
      }
    };
  go([], [], rows);
};

/* Build a single closed path around a connected group of rows.
 * Traces clockwise: top edge, right side down (chevrons + steps),
 * bottom edge, left side up (chevrons + steps). */
let outline_path =
    (~origin_col: float, ~origin_row: int, rows: list(row_data))
    : list(SvgUtil.Path.cmd) => {
  switch (rows) {
  | [] => []
  | [first, ..._] =>
    let last = List.last_exn(rows);
    let n = List.length(rows);

    let lx = (row: row_data) => left_x(row) -. origin_col;
    let rx = (row: row_data) => right_x(row) -. origin_col;
    let ty = (row: row_data) => float_of_int(row.row_num - origin_row);

    let top =
      SvgUtil.Path.[
        M({
          x: lx(first),
          y: ty(first),
        }),
        H({ x: rx(first) }),
      ];

    let right_side =
      rows
      |> List.mapi(~f=(i, row) => {
           let chevron = ShardDec.chevron(row.right_tip, Right);
           let step =
             if (i < n - 1) {
               let next = List.nth_exn(rows, i + 1);
               let rx_cur = rx(row);
               let rx_next = rx(next);
               if (Float.equal(rx_cur, rx_next)) {
                 [];
               } else {
                 [SvgUtil.Path.H({ x: rx_next })];
               };
             } else {
               [];
             };
           chevron @ step;
         })
      |> List.concat;

    let bottom = [SvgUtil.Path.H({ x: lx(last) })];

    let rows_rev = List.rev(rows);
    let left_side =
      rows_rev
      |> List.mapi(~f=(i, row) => {
           let chevron = ShardDec.chevron(row.left_tip, Left);
           let step =
             if (i < n - 1) {
               let next_up = List.nth_exn(rows_rev, i + 1);
               let lx_cur = lx(row);
               let lx_next = lx(next_up);
               if (Float.equal(lx_cur, lx_next)) {
                 [];
               } else {
                 [SvgUtil.Path.H({ x: lx_next })];
               };
             } else {
               [];
             };
           chevron @ step;
         })
      |> List.concat;

    top @ right_side @ bottom @ left_side @ [SvgUtil.Path.Z];
  };
};

type bbox = {
  min_col: float,
  max_col: float,
  min_row: int,
  max_row: int,
};

let bbox_of = (rows: list(row_data)): option(bbox) =>
  switch (rows) {
  | [] => None
  | [first, ...rest] =>
    let row_bounds = (row: row_data) => {
      let l_tip_x =
        left_x(row) -. Float.abs(ShardDec.caret_run(row.left_tip));
      let r_tip_x =
        right_x(row) +. Float.abs(ShardDec.caret_run(row.right_tip));
      (Float.min(left_x(row), l_tip_x), Float.max(right_x(row), r_tip_x));
    };
    let (l0, r0) = row_bounds(first);
    Some(
      List.fold_left(
        ~f=
          (bb, row) => {
            let (l, r) = row_bounds(row);
            {
              min_col: Float.min(bb.min_col, l),
              max_col: Float.max(bb.max_col, r),
              min_row: min(bb.min_row, row.row_num),
              max_row: max(bb.max_row, row.row_num),
            };
          },
        ~init={
          min_col: l0,
          max_col: r0,
          min_row: first.row_num,
          max_row: first.row_num,
        },
        rest,
      ),
    );
  };

/* Fraction of a group's width covered by the active-eval sweep bar. */
let sweep_width_ratio = 0.45;

let svg_of_group =
    (
      ~font_metrics: FontMetrics.t,
      ~clss: list(string),
      ~sweep: bool=false,
      rows: list(row_data),
    )
    : option(Node.t) =>
  switch (bbox_of(rows)) {
  | None => None
  | Some(bb) =>
    let width_f = bb.max_col -. bb.min_col;
    let height = bb.max_row - bb.min_row + 1;
    let height_f = float_of_int(height);

    let path_cmds =
      outline_path(~origin_col=bb.min_col, ~origin_row=bb.min_row, rows);
    /* Clip-path ids must be document-unique; derive one from the group's
     * bounding box (cols are fractional, so scale to tenths of a column). */
    let clip_id =
      sprintf(
        "incremental-active-%d-%d-%d-%d",
        int_of_float(bb.min_col *. 10.0),
        bb.min_row,
        int_of_float(bb.max_col *. 10.0),
        bb.max_row,
      );
    let active_sweep =
      if (sweep) {
        let sweep_width = Float.max(1.0, width_f *. sweep_width_ratio);
        [
          Node.create_svg(
            "defs",
            [
              Node.create_svg(
                "clipPath",
                ~attrs=[Attr.create("id", clip_id)],
                [SvgUtil.Path.view(~attrs=[], path_cmds)],
              ),
            ],
          ),
          Node.create_svg(
            "g",
            ~attrs=[Attr.create("clip-path", "url(#" ++ clip_id ++ ")")],
            [
              Node.create_svg(
                "rect",
                ~attrs=[
                  Attr.classes(["incremental-sweep"]),
                  Attr.create("x", "0"),
                  Attr.create("y", "0"),
                  Attr.create("width", sprintf("%f", sweep_width)),
                  Attr.create("height", sprintf("%f", height_f)),
                ],
                [],
              ),
            ],
          ),
        ];
      } else {
        [];
      };

    Some(
      Node.create_svg(
        "svg",
        ~attrs=[
          Attr.classes(["shard"] @ clss),
          Attr.create(
            "style",
            sprintf(
              "position: absolute; left: %fpx; top: %fpx; width: %fpx; height: %fpx;",
              bb.min_col *. font_metrics.col_width,
              FontMetrics.top_of(font_metrics, float_of_int(bb.min_row)),
              width_f *. font_metrics.col_width,
              FontMetrics.top_of(
                font_metrics,
                float_of_int(bb.min_row) +. height_f,
              )
              -. FontMetrics.top_of(font_metrics, float_of_int(bb.min_row)),
            ),
          ),
          Attr.create(
            "viewBox",
            sprintf("%f 0 %f %d", 0.0, width_f, height),
          ),
          Attr.create("preserveAspectRatio", "none"),
        ],
        [SvgUtil.Path.view(~attrs=[], path_cmds)] @ active_sweep,
      ),
    );
  };

/* Clip a char-level selection's rows to its boundaries. Drops rows
 * outside [left.row, right.row], adjusts the boundary rows' left/right
 * columns when a boundary falls mid-token (Inner caret), and turns a
 * blank row such a boundary falls on into a zero-width Drawn row at the
 * boundary, which is then clipped like any other. Blank rows between the
 * boundaries stay Blank, for bridge. */
let clip_char_selection =
    (~measured: Measured.t, z: Zipper.t, rows: list(row)): list(row) => {
  let content = z.selection.content;
  switch (content, rows) {
  | ([], _)
  | (_, []) => rows
  | ([_, ..._], [_, ..._]) =>
    /* Determine left/right inner offsets based on focus direction.
     * Content is always left-to-right spatially.
     * focus=Right: anchor at left, focus at right.
     * focus=Left: focus at left, anchor at right.
     *
     * When smart_rounded is set, the anchor end displays at the outer
     * boundary of its piece (even if anchor_caret is Inner) — the
     * selection has been rounded up beyond the starting token. */
    let anchor_inner: option(int) =
      z.selection.smart_rounded
        ? None
        : (
          switch (z.selection.anchor_caret) {
          | CaretBase.Inner(n) => Some(n)
          | CaretBase.Outer => None
          }
        );
    let focus_inner: option(int) =
      switch (z.caret) {
      | Inner(n) => Some(n)
      | Outer => None
      };
    let (left_inner, right_inner) =
      switch (z.selection.focus) {
      | Right => (anchor_inner, focus_inner)
      | Left => (focus_inner, anchor_inner)
      };

    /* The boundary point, and the column where the token's line through
     * it ends on the selected side: its end for the left boundary, its
     * start for the right one */
    let boundary = (inner, piece, d) => {
      let shards = Piece.disassemble(piece);
      let shard =
        Direction.equal(d, Left)
          ? List.hd_exn(shards) : List.last_exn(shards);
      let m = Measured.find_p(shard, measured);
      switch (inner, Piece.token_of(shard)) {
      | (Some(n), Some(tok)) =>
        let p = Measured.point_in_token(m, tok, n + 1);
        let (before, after) = Token.split_nth(tok, n + 1);
        let lines = String.split(~on='\n');
        (
          p,
          Direction.equal(d, Left)
            ? p.col + Token.columns(List.hd_exn(lines(after)))
            : p.col - Token.columns(List.last_exn(lines(before))),
        );
      | (None, _)
      | (Some(_), None) =>
        let p = Direction.equal(d, Left) ? m.origin : m.last;
        (p, p.col);
      };
    };
    let (left, left_edge) =
      boundary(left_inner, List.hd_exn(content), Left);
    let (right, right_edge) =
      boundary(right_inner, List.last_exn(content), Right);
    let on_left = row => row == left.row && Option.is_some(left_inner);
    let on_right = row => row == right.row && Option.is_some(right_inner);
    /* A boundary inside whitespace the backing skips (a comment line's
     * indentation) lies at or past the row's other edge, and one on a
     * blank row starts it at zero width; the selected part of that row is
     * then whitespace, drawn out to the token line's edge as code rows
     * draw selected whitespace. Blank rows between the boundaries are
     * bridged afterwards, from the clipped rows around them. */
    let clip = (m: Measured.measurement, (l_tip, r_tip)) => {
      let row = m.origin.row;
      let left_col =
        if (on_left(row)) {
          Some(left.col);
        } else if (on_right(row) && right.col <= m.origin.col) {
          Some(right_edge);
        } else {
          None;
        };
      let right_col =
        if (on_right(row)) {
          Some(right.col);
        } else if (on_left(row) && left.col >= m.last.col) {
          Some(left_edge);
        } else {
          None;
        };
      Drawn(
        Measured.{
          origin: {
            row,
            col: Option.value(left_col, ~default=m.origin.col),
          },
          last: {
            row,
            col: Option.value(right_col, ~default=m.last.col),
          },
        },
        (
          Option.is_some(left_col) ? None : l_tip,
          Option.is_some(right_col) ? None : r_tip,
        ),
      );
    };
    rows
    |> List.filter(~f=row => {
         let n =
           switch (row) {
           | Drawn(m, _) => m.origin.row
           | Blank(n) => n
           };
         n >= left.row && n <= right.row;
       })
    |> List.map(
         ~f=
           fun
           | Drawn(m, tips) => clip(m, tips)
           | Blank(n) when on_left(n) || on_right(n) => {
               let col = on_left(n) ? left.col : right.col;
               let p =
                 Point.{
                   row: n,
                   col,
                 };
               clip(
                 {
                   origin: p,
                   last: p,
                 },
                 (None, None),
               );
             }
           | Blank(_) as blank => blank,
       );
  };
};

/* The rows of a selection's backing: char-level boundaries are clipped
 * before blank rows are bridged, so those follow the clipped rows */
let selection_rows =
    (
      ~measured: Measured.t,
      ~shape_map: ProjectorCore.Shape.Map.t,
      z: Zipper.t,
    )
    : list(row_data) =>
  segment_rows(
    ~measured,
    ~shape_map,
    ~shape_init=Some(fst(Siblings.shapes(z.relatives.siblings))),
    z.selection.content,
  )
  |> clip_char_selection(~measured, z)
  |> bridge
  |> List.map(~f=((m, tips)) => row_data_of(m, tips));

/* --- Public API --- */

let of_segment =
    (
      ~measured: Measured.t,
      ~shape_map: ProjectorCore.Shape.Map.t,
      ~font_metrics: FontMetrics.t,
      ~shape_init: ShardDec.tip,
      ~clss: list(string),
      ~sweep: bool=false,
      segment: Segment.t,
    )
    : list(Node.t) => {
  let rows =
    rows_of_segment(~measured, ~shape_map, ~shape_init, segment)
    |> List.map(~f=((m, tips)) => row_data_of(m, tips));
  let groups = group_consecutive(rows);
  List.filter_map(~f=svg_of_group(~font_metrics, ~clss, ~sweep), groups);
};

let selection =
    (
      ~measured: Measured.t,
      ~shape_map: ProjectorCore.Shape.Map.t,
      ~font_metrics: FontMetrics.t,
      z: Zipper.t,
    ) => {
  let rows = selection_rows(~measured, ~shape_map, z);
  let clss = ["selected", Selection.buffer_cls(z.selection)];
  let groups = group_consecutive(rows);
  div_c(
    "selects",
    List.filter_map(~f=svg_of_group(~font_metrics, ~clss), groups),
  );
};

// Expands selection to make it a subtree of the exp
let selection_expanded =
    (
      ~measured: Measured.t,
      ~shape_map: ProjectorCore.Shape.Map.t,
      ~font_metrics: FontMetrics.t,
      ~term_data: TermData.t,
      z: Zipper.t,
    ) =>
  div_c(
    "selects",
    switch (
      TermData.get_root_id_using_ranges(
        z.selection.content,
        term_data,
        measured,
      )
    ) {
    | None => []
    | Some(id) =>
      let seg = TermData.segment(id, term_data);
      switch (seg) {
      | None => []
      | Some(seg) =>
        of_segment(
          ~measured,
          ~shape_map,
          ~font_metrics,
          ~shape_init=Some(fst(Siblings.shapes(z.relatives.siblings))),
          ~clss=["selected-expanded", Selection.buffer_cls(z.selection)],
          seg,
        )
        @ of_segment(
            ~measured,
            ~shape_map,
            ~font_metrics,
            ~shape_init=Some(fst(Siblings.shapes(z.relatives.siblings))),
            ~clss=["selected", Selection.buffer_cls(z.selection)],
            z.selection.content,
          )
      };
    },
  );

let color =
    (
      ~syntax: CachedSyntax.t,
      ~font_metrics: FontMetrics.t,
      ~sweep: bool=false,
      clss: list(string),
      id: Id.t,
    ) =>
  switch (TermData.segment(id, syntax.term_data)) {
  /* A term inside a projector is not on screen, but the explainer may still
     ask to color it: with the caret on a fold it colors the parts of the
     folded term. A segment is laid out whole or not at all, so its first
     piece answers for it. */
  | Some([first, ..._] as segment)
      when Measured.is_laid_out(first, syntax.measured) =>
    of_segment(
      ~measured=syntax.measured,
      ~shape_map=syntax.shape_map,
      ~font_metrics,
      ~shape_init=Some(Convex),
      ~clss,
      ~sweep,
      segment,
    )
  | Some(_)
  | None => []
  };

let hiding_projectors = (syntax: CachedSyntax.t): Id.Map.t(Base.projector) => {
  let rec add = (pr, acc, piece: Piece.t) => {
    let acc = Id.Map.set(acc, ~key=Piece.id(piece), ~data=pr);
    switch (piece) {
    | Tile(t) =>
      List.fold(t.children, ~init=acc, ~f=(acc, seg) =>
        List.fold(seg, ~init=acc, ~f=add(pr))
      )
    | Projector(inner) => add(pr, acc, inner.syntax)
    | Secondary(_)
    | Grout(_) => acc
    };
  };
  Id.Map.data(syntax.projectors)
  |> List.filter(~f=(pr: Base.projector) =>
       Id.Map.mem(syntax.measured.projectors, pr.id)
     )
  |> List.fold_right(~init=Id.Map.empty, ~f=(pr: Base.projector, acc) =>
       add(pr, acc, pr.syntax)
     );
};

let hiding_memo: ref(option((CachedSyntax.t, Id.Map.t(Base.projector)))) =
  ref(None);

let projector_hiding =
    (syntax: CachedSyntax.t, id: Id.t): option(Base.projector) => {
  let hiding =
    switch (hiding_memo^) {
    | Some((of_, hiding)) when phys_equal(of_, syntax) => hiding
    | _ =>
      let hiding = hiding_projectors(syntax);
      hiding_memo := Some((syntax, hiding));
      hiding;
    };
  Id.Map.find(hiding, id);
};

let color_visible_tile =
    (
      ~syntax: CachedSyntax.t,
      ~font_metrics: FontMetrics.t,
      clss: list(string),
      id: Id.t,
    ) => {
  let rec find = (seg: Segment.t): option(Tile.t) =>
    List.find_map(
      seg,
      ~f=
        fun
        | Piece.Tile(t) when Id.equal(t.id, id) => Some(t)
        | Piece.Tile(t) => List.find_map(t.children, ~f=find)
        | _ => None,
    );
  let measured = (piece: Piece.t) => {
    let id = Piece.id(piece);
    Id.Map.mem(syntax.measured.tiles, id)
    || Id.Map.mem(syntax.measured.grout, id)
    || Id.Map.mem(syntax.measured.secondary, id)
    || Id.Map.mem(syntax.measured.projectors, id);
  };
  let segment = TermData.segment(id, syntax.term_data);
  let term_ids =
    Option.value_map(
      Id.Map.find(syntax.terms, id),
      ~default=[id],
      ~f=Language.Any.ids,
    );
  let roots =
    Option.value_map(
      Id.Map.find(syntax.term_data, id),
      ~default=[],
      ~f=({ base_seg, _ }: TermData.data) =>
      List.filter_map(
        base_seg,
        ~f=
          fun
          | Piece.Tile(t) when List.mem(term_ids, t.id, ~equal=Id.equal) =>
            Some(t)
          | _ => None,
      )
    );
  let shards = (t: Tile.t) =>
    Id.Map.mem(syntax.measured.tiles, t.id)
      ? List.concat_map(t.shards, ~f=i =>
          of_segment(
            ~measured=syntax.measured,
            ~shape_map=syntax.shape_map,
            ~font_metrics,
            ~shape_init=Some(Convex),
            ~clss,
            [Tile(Tile.shard_of(t, i))],
          )
        )
      : [];
  switch (Option.bind(segment, ~f=find)) {
  | Some(t) =>
    List.exists(roots, ~f=root => Id.equal(root.id, t.id))
      ? List.concat_map(roots, ~f=shards) : shards(t)
  | None
      when
        Option.for_all(segment, ~f=segment =>
          List.for_all(segment, ~f=measured)
        ) =>
    color(~syntax, ~font_metrics, clss, id)
  | None => []
  };
};

let color_tile =
    (
      ~syntax: CachedSyntax.t,
      ~font_metrics: FontMetrics.t,
      clss: list(string),
      id: Id.t,
    ) =>
  switch (projector_hiding(syntax, id)) {
  | Some(pr) =>
    of_segment(
      ~measured=syntax.measured,
      ~shape_map=syntax.shape_map,
      ~font_metrics,
      ~shape_init=Some(Convex),
      ~clss,
      [Projector(pr)],
    )
  | None => color_visible_tile(~syntax, ~font_metrics, clss, id)
  };

let colors =
    (
      ~font_metrics: FontMetrics.t,
      ~syntax: CachedSyntax.t,
      color_highlights: option(ColorSteps.colorMap),
    ) =>
  div_c(
    "color-highlights",
    List.concat_map(
      ~f=
        ((id, c)) =>
          String.is_prefix(c, ~prefix="source-")
            ? color_tile(
                ~syntax,
                ~font_metrics,
                [
                  "highlight-code-" ++ c,
                  ...Haz3lcore.JointProbeMarks.faded^(id)
                       ? ["source-faded"] : [],
                ],
                id,
              )
            : color(~syntax, ~font_metrics, ["highlight-code-" ++ c], id),
      switch (color_highlights) {
      | Some(colorMap) => ColorSteps.to_list(colorMap)
      | _ => []
      },
    ),
  );

let range_eq = ((o1, l1), (o2, l2)) =>
  Point.equals(o1, o2) && Point.equals(l1, l2);

/* The ids that have a place in the text, with it */
let ranged_ids = (~syntax: CachedSyntax.t, ids: list(Id.t)) =>
  List.filter_map(ids, ~f=id =>
    TermData.extreme_measures(id, syntax.term_data, syntax.measured)
    |> Option.map(~f=range => (id, range))
  );

type pending = {
  inactive: list(Id.t),
  active: option(Id.t),
};

let pending =
    (
      ~syntax: CachedSyntax.t,
      ~visible: option(Globals.VisibleRows.t),
      ~show_active: bool,
      waiting: Language.EvalWorklist.t,
    )
    : pending => {
  let compare = ((_, (o1, l1)), (_, (o2, l2))) =>
    switch (Point.compare(o1, o2)) {
    | 0 => Point.compare(l1, l2)
    | c => c
    };
  let places =
    Id.Map.keys(waiting)
    |> ranged_ids(~syntax)
    |> List.stable_sort(~compare);
  let first = show_active ? List.hd(places) : None;
  let (active, inactive) =
    Globals.VisibleRows.filter(
      visible, places, ((_, (origin, last): (Point.t, Point.t))) =>
      (origin.row, last.row)
    )
    |> List.partition_tf(~f=((_, range)) =>
         Option.exists(first, ~f=((_, first)) => range_eq(first, range))
       );
  {
    inactive: List.map(~f=fst, inactive),
    active: List.hd(active) |> Option.map(~f=fst),
  };
};

let joint_edge_filter = (hue: string): Virtual_dom.Vdom.Node.t => {
  open Virtual_dom.Vdom;
  let el = (tag, attrs, children) =>
    Node.create_svg(
      tag,
      ~attrs=List.map(attrs, ~f=((k, v)) => Attr.create(k, v)),
      children,
    );
  el(
    "svg",
    [
      ("class", "joint-edge-defs " ++ hue),
      ("width", "0"),
      ("height", "0"),
    ],
    [
      el(
        "filter",
        [
          ("id", "joint-edge-" ++ hue),
          ("filterUnits", "userSpaceOnUse"),
          ("x", "-200"),
          ("y", "-200"),
          ("width", "8000"),
          ("height", "40000"),
          ("color-interpolation-filters", "sRGB"),
        ],
        [
          el(
            "feMorphology",
            [
              ("in", "SourceAlpha"),
              ("operator", "dilate"),
              ("radius", "2 0"),
              ("result", "bridged"),
            ],
            [],
          ),
          el(
            "feMorphology",
            [
              ("in", "bridged"),
              ("operator", "erode"),
              ("radius", "2 0"),
              ("result", "solid"),
            ],
            [],
          ),
          el(
            "feMorphology",
            [
              ("in", "solid"),
              ("operator", "dilate"),
              ("radius", "1.4 0"),
              ("result", "wide"),
            ],
            [],
          ),
          el(
            "feComposite",
            [
              ("in", "wide"),
              ("in2", "solid"),
              ("operator", "out"),
              ("result", "rim"),
            ],
            [],
          ),
          el("feFlood", [("class", "joint-edge-ink")], []),
          el(
            "feComposite",
            [("in2", "rim"), ("operator", "in"), ("result", "edge")],
            [],
          ),
          el(
            "feComponentTransfer",
            [("in", "SourceGraphic"), ("result", "fill")],
            [el("feFuncA", [("type", "linear"), ("slope", "0.65")], [])],
          ),
          el(
            "feMerge",
            [],
            [
              el("feMergeNode", [("in", "fill")], []),
              el("feMergeNode", [("in", "edge")], []),
            ],
          ),
        ],
      ),
    ],
  );
};

let joint_gaps =
    (marked: Id.Set.t, seg: Segment.t): list((ShardDec.tip, Segment.t)) => {
  let right = (p: Piece.t): ShardDec.tip =>
    Option.map(Piece.nibs(p), ~f=((_, r: Nib.t)) => r.shape);
  let rec go = (left: ShardDec.tip, closed: bool, seg: Segment.t) => {
    let emit = (prev: ShardDec.tip, run) =>
      switch (prev, run) {
      | (Some(_), [_, ..._]) => [(prev, List.rev(run))]
      | _ => []
      };
    let (prev, run, acc) =
      List.fold(
        seg, ~init=(left, [], []), ~f=((prev, run, acc), p: Piece.t) =>
        switch (p) {
        | Secondary(w) when Secondary.is_space(w) =>
          Option.is_none(prev)
            ? (prev, run, acc) : (prev, [p, ...run], acc)
        | Tile(t) when Id.Set.mem(marked, t.id) =>
          let inner =
            List.concat(
              List.mapi(t.children, ~f=(i, c) =>
                go(right(Tile(Tile.shard_of(t, i))), true, c)
              ),
            );
          (right(p), [], acc @ emit(prev, run) @ inner);
        | Tile(t) =>
          let inner = List.concat_map(t.children, ~f=c => go(None, false, c));
          (None, [], acc @ inner);
        | Projector(pr) when Id.Set.mem(marked, pr.id) => (
            right(p),
            [],
            acc @ emit(prev, run),
          )
        | _ => (None, [], acc)
        }
      );
    closed ? acc @ emit(prev, run) : acc;
  };
  go(None, false, seg);
};

let joint_layers =
    (
      ~font_metrics: FontMetrics.t,
      ~syntax: CachedSyntax.t,
      ~hue: list(string),
      marks: list((Id.t, list(string))),
    )
    : (Node.t, Node.t) => {
  let own =
    List.filter(marks, ~f=((_, clss)) =>
      List.mem(clss, "joint-own", ~equal=String.equal)
    );
  let gaps = (~clss, marks) =>
    List.concat_map(
      joint_gaps(Id.Set.of_list(List.map(marks, ~f=fst)), syntax.segment),
      ~f=((shape_init, run)) =>
      of_segment(
        ~measured=syntax.measured,
        ~shape_map=syntax.shape_map,
        ~font_metrics,
        ~shape_init,
        ~clss,
        run,
      )
    );
  let is_source = c => String.equal(c, "joint-qsrc");
  let outlined =
    List.filter(marks, ~f=((_, clss)) => List.exists(clss, ~f=is_source));
  let layer = (name, nodes) =>
    div_c(String.concat(~sep=" ", [name, ...hue]), nodes);
  let fills =
    layer(
      "joint-highlights",
      List.concat_map(marks, ~f=((id, clss)) =>
        color_tile(~syntax, ~font_metrics, clss, id)
      )
      @ gaps(~clss=["joint-hl", "joint-gap"], marks)
      @ (
        switch (own) {
        | [] => []
        | [(_, clss), ..._] =>
          gaps(
            ~clss=[
              "joint-gap",
              ...List.filter(clss, ~f=c => !String.equal(c, "joint-qsrc")),
            ],
            own,
          )
        }
      ),
    );
  let outlines =
    layer(
      "joint-outlines",
      List.concat_map(outlined, ~f=((id, clss)) =>
        color_tile(~syntax, ~font_metrics, clss, id)
      ),
    );
  (fills, outlines);
};

let joint_hues = ["probe-syn", "probe-ana", "probe-mixed"];

let joint =
    (
      ~font_metrics: FontMetrics.t,
      ~syntax: CachedSyntax.t,
      ~hue: list(string),
      marks: list((Id.t, list(string))),
    ) => {
  let hue_of = clss =>
    List.find(joint_hues, ~f=h => List.mem(clss, h, ~equal=String.equal));
  let group = h =>
    List.filter(marks, ~f=((_, clss)) =>
      Option.equal(String.equal, hue_of(clss), h)
    );
  let layers = (hue, marks) =>
    List.is_empty(marks)
      ? None : Some(joint_layers(~font_metrics, ~syntax, ~hue, marks));
  let groups =
    [(hue, group(None))]
    @ List.map(joint_hues, ~f=h => ([h], group(Some(h))));
  let (fills, outlines) =
    List.filter_map(groups, ~f=((hue, marks)) => layers(hue, marks))
    |> List.unzip;
  div_c("joint-layers", fills @ outlines);
};

/* `predicted_reuse` is the ReusePass plan (not the accumulating cache). */
let incr_eval =
    (
      ~font_metrics: FontMetrics.t,
      ~syntax: CachedSyntax.t,
      ~pending_eval_ids: Language.EvalWorklist.t=Id.Map.empty,
      ~visible: option(Globals.VisibleRows.t)=?,
      ~show_active_eval: bool=false,
      ~show_frozen: bool=true,
      incr_eval: Language.EvaluatorState.incr_eval,
    ) => {
  let range_contains = ((o1, l1), (o2, l2)) =>
    Point.compare(o1, o2) <= 0 && Point.compare(l2, l1) <= 0;
  let outermost = ranged_ids =>
    List.fold_left(
      ~f=
        (acc, (id, r)) =>
          if (List.exists(
                ~f=((_, r2)) => range_contains(r2, r) && !range_eq(r2, r),
                ranged_ids,
              )
              || List.exists(~f=((_, r2)) => range_eq(r2, r), acc)) {
            acc;
          } else {
            [(id, r), ...acc];
          },
      ~init=[],
      ranged_ids,
    );
  let frozen_ids = show_frozen ? Language.IncrEval.frozen_ids(incr_eval) : [];
  let frozen_outermost =
    frozen_ids
    |> List.dedup_and_sort(~compare=Id.compare)
    |> ranged_ids(~syntax)
    |> outermost;
  let pending =
    pending(
      ~syntax,
      ~visible,
      ~show_active=show_active_eval,
      pending_eval_ids,
    );
  div_c(
    "incremental-highlights",
    List.concat_map(
      ~f=
        ((id, _)) =>
          color(~syntax, ~font_metrics, ["incremental-frozen"], id),
      frozen_outermost,
    )
    @ List.concat_map(
        ~f=color(~syntax, ~font_metrics, ["incremental-pending"]),
        pending.inactive,
      )
    @ List.concat_map(
        ~f=
          color(
            ~syntax,
            ~font_metrics,
            ~sweep=true,
            ["incremental-pending", "incremental-active"],
          ),
        Option.to_list(pending.active),
      ),
  );
};
