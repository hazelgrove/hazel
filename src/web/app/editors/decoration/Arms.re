open Util;
open Haz3lcore;
open Virtual_dom.Vdom;
open SvgUtil;
open Measured;
open SvgUtil.Path;
open Poly;

/* This module is responsible for drawing the term indication decorations,
 * consisting of hexagonal delimiter decorations and the paths between them */

type path = list(Path.cmd);
type positioned_path = (Point.t, path);
type tile_data = list((Id.t, Mold.t, Shards.t));

let svg =
    (
      ~font_metrics: FontMetrics.t,
      ~path_cls: list(string),
      (origin, path): positioned_path,
    )
    : Node.t =>
  DecUtil.code_svg(~font_metrics, ~origin, ~path_cls, path);

let shards_of_tiles = (tiles: tile_data) =>
  tiles
  |> List.concat_map(~f=((_, _, shards)) => shards)
  |> List.sort(~compare=(m1, m2) =>
       Point.compare(snd(m1).origin, snd(m2).origin)
     );

let rep_tips = (tiles: tile_data) => {
  assert(!List.is_empty(tiles));
  let (_, rep_mold, _) = List.hd_exn(tiles);
  let (l, r) = rep_mold.nibs;
  let (l, r) = ShardDec.tips_of_shapes((l.shape, r.shape));
  (
    Option.map(~f=Nib.Shape.direction_of(Left), l),
    Option.map(~f=Nib.Shape.direction_of(Right), r),
  );
};

/* Find the leftmost column for decoration paths.
 * Uses content_start (first non-whitespace) instead of absolute left edge. */
let min_col = (~first: Point.t, ~last: Point.t, ~rows: Measured.t): int =>
  min(
    first.col,
    Measured.min_col_of_rows(List.range(first.row, last.row + 1), rows),
  );

/* Truncate a term extent's right edge at a completion clip point
   (see completion_clip below). */
let apply_clip = (clip: option(Point.t), r: Point.t): Point.t =>
  switch (clip) {
  | Some(c) when Point.compare(c, r) < 0 => c
  | Some(_)
  | None => r
  };

let m_horizontal = (~hx, ~first: Point.t, ~last: Point.t): path => [
  m(~x=0, ~y=1) |> cmdfudge(~x=hx),
  h(~x=last.col - first.col),
];

let hook = (hx, x, y) =>
  L_({
    dx: float_of_int(x) *. hx,
    dy: float_of_int(y) *. hx /. 2.,
  });

let l_horizontal = (~hx: float, ~first: Point.t, ~last: Point.t): path => [
  m(~x=0, ~y=1) |> cmdfudge(~x=-. hx, ~y=-. hx /. 2.),
  hook(hx, 1, 1),
  h(~x=last.col - first.col),
];

let r_horizontal = (~hx: float, ~first: Point.t, ~last: Point.t): path => [
  m(~x=0, ~y=1),
  h(~x=last.col - first.col),
  hook(hx, 1, -1),
];

/* This draws a C-shaped path with chamfered corners opening to the right.
 * The corners have radius `hx`, and the C is intended to be drawn starting
 * at the point `first` (at row offset `vf_delta`: 0 for the top edge of
 * `first`'s row, 1 for the bottom), with the initial (top) stroke of the C
 * going towards the left, then down, then right. If the C would have no
 * bottom edge, that is, when the last point aligns with `min_col`, the C
 * ends one line early. When that leaves no vertical drop (starting at row
 * offset 1 with `last` on the next row at `min_col`), only the horizontal
 * stroke is drawn—or nothing if `first` is already at `min_col`. */
let base_path =
    (
      ~vf_delta: int,
      ~hx: float,
      ~min_col: int,
      ~first: Point.t,
      ~last: Point.t,
    )
    : path => {
  let v_delta = last.col == min_col ? 0 : 1;
  if (last.row - first.row + v_delta <= vf_delta) {
    first.col == min_col ? [] : [h(~x=min_col - first.col)];
  } else {
    [
      h(~x=min_col - first.col),
      hook(hx, -1, 1),
      v(~y=last.row - first.row + v_delta) |> cmdfudge(~y=-. hx /. 2.),
      hook(hx, 1, 1),
      h(~x=last.col - first.col),
    ];
  };
};

/* This draws a C-shaped path without edge hooks */
let m_vertical =
    (~hx: float, ~min_col: int, ~first: Point.t, ~last: Point.t): path =>
  switch (base_path(~vf_delta=1, ~hx, ~min_col, ~first, ~last)) {
  | [] => []
  | path => [m(~x=0, ~y=1) |> cmdfudge(~x=hx), ...path]
  };

/* This draws a C-shaped path with a hook on the right */
let r_vertical =
    (~hx: float, ~min_col: int, ~first: Point.t, ~last: Point.t): path =>
  [
    m(~x=0, ~y=1) |> cmdfudge(~x=hx),
    ...base_path(~vf_delta=1, ~hx, ~min_col, ~first, ~last),
  ]
  @ [hook(hx, 1, -1)];

/* This draws a C-shaped path with a hook on the left */
let l_vertical =
    (~flip: bool, ~hx: float, ~min_col: int, ~first: Point.t, ~last: Point.t)
    : path => {
  let vf_delta = first.col == min_col ? 0 : 1;
  [
    m(~x=0, ~y=vf_delta)
    |> cmdfudge(~y=float_of_int(vf_delta) *. (-. hx) /. 2.),
    hook(hx, flip ? vf_delta : - vf_delta, vf_delta), /* hacky; don't draw if vf_delta==0 */
    ...base_path(~vf_delta, ~hx, ~min_col, ~first, ~last),
  ];
};

/* This draws the inner lines between shards; that is, lines other than
 * those that have one end not touching a shard. These are drawn by considering
 * the shards divided into lists representing rows. Pairs of shards in the same list,
 * and hence on the same row, get a horizontal line between them (`m_horizontal`).
 * Pairs of shards that span two lists, and hence rows, get paths between them
 * (`m_vertical`), omitting any empty path (touching shards on consecutive rows
 * that both sit at `min_col`). */
let inner_lines =
    (~shard_rows: list(Shards.t), ~hx: float, ~min_col: int)
    : list(positioned_path) => {
  let horizontals =
    shard_rows
    |> List.map(~f=ListUtil.neighbors)
    |> List.concat_map(
         ~f=
           List.map(~f=((l, r)) => {
             let first = snd(l).origin;
             let last = snd(r).origin;
             (first, m_horizontal(~hx, ~first, ~last));
           }),
       );
  let verticals =
    shard_rows
    |> ListUtil.neighbors
    |> List.filter_map(~f=((l, r)) => {
         assert(!List.is_empty(l));
         assert(!List.is_empty(r));
         let first = snd(List.hd_exn(l)).origin;
         let last = snd(List.hd_exn(r)).origin;
         if (last.row > first.row) {
           switch (m_vertical(~first, ~last, ~min_col, ~hx)) {
           | [] => None
           | path => Some((first, path))
           };
         } else {
           None;
         };
       });
  horizontals @ verticals;
};

/* Draws a path between the leftwards edge of the term and the tile's
 * first shard. If these are on the same line, this is just a horizontal
 * line with a hook on the left side ('l_horizontal`); otherwise, it's a
 * C-shaped path between the points, extending leftward to the minimum
 * enclosed leftward column containing program text. */
let l_path =
    (~flip: bool, ~min_col: int, ~last: Point.t, ~hx: float, ~first: Point.t)
    : option(positioned_path) =>
  if (last.row > first.row) {
    Some((first, l_vertical(~flip, ~hx, ~first, ~last, ~min_col)));
  } else if (Point.compare(last, first) > 0) {
    Some((first, l_horizontal(~hx, ~first, ~last)));
  } else {
    None;
  };

/* See l-path */
let r_path =
    (~min_col: int, ~first: Point.t, ~hx: float, ~last: Point.t)
    : option(positioned_path) =>
  if (last.row > first.row) {
    Some((first, r_vertical(~hx, ~first, ~last, ~min_col)));
  } else if (Point.compare(last, first) > 0) {
    Some((first, r_horizontal(~hx, ~first, ~last)));
  } else {
    None;
  };

/* This draws the paths which connect the leftwards edge of the term to
 * the term's leftwardsmost shard, pairs of shards, and the rightwardsmost
 * shard to the rightwards edge of the term */
let paths =
    (
      ~refine_sort: (Id.t, Sort.t) => Sort.t=(_, sort) => sort,
      tiles: tile_data,
      line_clss: list(string),
      font_metrics: FontMetrics.t,
      min_col: int,
      (first, last): (Point.t, Point.t),
    )
    : list(Node.t) =>
  switch (tiles) {
  | [] => []
  | [(id, { out: mold_out, _ }, _), ..._] =>
    let sort = refine_sort(id, mold_out);
    let shards = shards_of_tiles(tiles);
    assert(!List.is_empty(shards));
    let path_cls = ["child-line", Sort.class_of(sort)] @ line_clss;
    let hx = Float.abs(ShardDec.offset_of(fst(rep_tips(tiles))));
    let shard_rows = Shards.split_by_row(shards);
    List.concat([
      l_path(
        ~flip=false,
        ~hx,
        ~min_col,
        ~first,
        ~last=snd(List.hd_exn(shards)).origin,
      )
      |> Option.to_list,
      r_path(~hx, ~min_col, ~first=snd(List.last_exn(shards)).last, ~last)
      |> Option.to_list,
      inner_lines(~hx, ~min_col, ~shard_rows),
    ])
    |> List.map(~f=svg(~font_metrics, ~path_cls));
  };

/* This draws the shards backing decorations,
 * i.e. the hexagons under the term's delimiters */
let shards =
    (
      ~refine_sort: (Id.t, Sort.t) => Sort.t=(_, sort) => sort,
      ~attr: option(list(Attr.t))=?,
      ~font_metrics: FontMetrics.t,
      ~base_clss: option(string),
      tiles: tile_data,
    )
    : list(Node.t) =>
  List.concat_map(
    ~f=
      ((id, mold: Mold.t, shards: list(Shards.shard))) => {
        let sort = refine_sort(id, mold.out);
        List.map(
          ~f=
            ((index: int, measurement: Measured.measurement)) =>
              ShardDec.simple(
                ~attr?,
                {
                  font_metrics,
                  measurement,
                  tips:
                    ShardDec.tips_of_shapes(Mold.nib_shapes(~index, mold)),
                },
                Option.to_list(base_clss)
                @ ["indicated", Sort.class_of(sort)],
              ),
          shards,
        );
      },
    tiles,
  );

/* The glyphs and paths of a mark read just their shards, refined
   sorts and range, plus the leftmost column along that range. Preserve
   the VDOM nodes across checks and edits elsewhere on the page. Never
   retain an attribute (which can hold an event handler) or a row map. */
type drawing = (
  tile_data,
  list(Sort.t),
  (Point.t, Point.t),
  int,
  FontMetrics.t,
  list(string),
  option(string),
);
let drawings: Swept.t(Id.t, (drawing, list(Node.t))) = Swept.mk();

/* This draws the indication decoration for a term, comprising shard
 * decorations and paths between the shards and the edges of the term */
let term =
    (
      ~refine_sort: (Id.t, Sort.t) => Sort.t=(_, sort) => sort,
      ~attr: option(list(Attr.t))=?,
      ~font_metrics: FontMetrics.t,
      ~rows: Measured.t,
      ~tiles: tile_data,
      ~line_clss: list(string)=[],
      ~base_clss: option(string)=?,
      range: (Point.t, Point.t),
    )
    : list(Node.t) =>
  switch (tiles) {
  | [] => []
  | [(id, _, _), ..._] =>
    let left = min_col(~first=fst(range), ~last=snd(range), ~rows);
    let render = () =>
      shards(~refine_sort, ~attr?, ~font_metrics, ~base_clss, tiles)
      @ paths(~refine_sort, tiles, line_clss, font_metrics, left, range);
    if (Option.is_some(attr)) {
      render();
    } else {
      let drawing = (
        tiles,
        List.map(tiles, ~f=((id, mold, _)) => refine_sort(id, mold.out)),
        range,
        left,
        font_metrics,
        line_clss,
        base_clss,
      );
      switch (Swept.find_opt(drawings, id)) {
      | Some((previous, nodes)) when previous == drawing => nodes
      | _ =>
        let nodes = render();
        Swept.replace(drawings, id, (drawing, nodes));
        nodes;
      };
    };
  };

/* the rep id of [id]'s term, and that term; None when the syntax lacks
   either (a piece its parse left out), so a decoration draws nothing */
let rep_of = (id: Id.t, terms: TermMap.t): option((Id.t, Language.Any.t)) =>
  switch (Id.Map.find(terms, id)) {
  | Some(t) =>
    let rep = Language.Any.rep_id(t);
    Option.map(~f=t => (rep, t), Id.Map.find(terms, rep));
  | None => None
  };

let tiles_data =
    (
      ~term_data: TermData.t,
      ~terms: TermMap.t,
      ~measured: Measured.t,
      tile: Tile.t,
    ) => {
  let msg = "Arms.tiles_data";
  let of_tile = (id: Id.t) => {
    open OptUtil.Syntax;
    let+ tile = TermData.root_tile(id, term_data);
    (id, Tile.mold(tile), Measured.find_shards(~msg, tile, measured));
  };
  switch (rep_of(tile.id, terms)) {
  | Some((_, t)) => t |> Language.Any.form_ids |> List.filter_map(~f=of_tile)
  | None => []
  };
};

let term =
    (
      ~refine_sort: (Id.t, Sort.t) => Sort.t=(_, sort) => sort,
      ~term_data: TermData.t,
      ~terms: TermMap.t,
      ~measured: Measured.t,
      ~font_metrics: FontMetrics.t,
      ~attr: option(list(Attr.t))=?,
      ~clip_right: option(Point.t)=None,
      tile: Tile.t,
    )
    : list(Node.t) =>
  switch (rep_of(tile.id, terms)) {
  | None => []
  | Some((id, any_term)) =>
    /* Module decoration: semicolons render as lone shards (no arms),
       curly braces render as a pair (arms between braces, excluding semicolons) */
    let is_module_or_sig = Language.Any.is_module_or_sig(any_term);
    let is_semi = Tile.is_semi(tile);
    let is_not_semi_tile = ((tid, _, _)) =>
      Option.for_all(TermData.root_tile(tid, term_data), ~f=t =>
        !Tile.is_semi(t)
      );

    if (is_module_or_sig && is_semi) {
      let measured_root = {
        open OptUtil.Syntax;
        let* t = TermData.root_tile(tile.id, term_data);
        /* not measured, e.g. inside a fold */
        let+ shards = Measured.find_shards_by_id(t.id, measured);
        (t, shards);
      };
      switch (measured_root) {
      | Some((t, tile_shards)) =>
        shards(
          ~refine_sort,
          ~attr?,
          ~font_metrics,
          ~base_clss=None,
          [(tile.id, Tile.mold(t), tile_shards)],
        )
      | None => []
      };
    } else {
      switch (TermData.extreme_measures(id, term_data, measured)) {
      | Some((l, r)) =>
        let r = apply_clip(clip_right, r);
        let tiles = tiles_data(~term_data, ~terms, ~measured, tile);
        let tiles =
          is_module_or_sig ? List.filter(~f=is_not_semi_tile, tiles) : tiles;
        term(
          ~refine_sort,
          ~font_metrics,
          ~rows=measured,
          ~tiles,
          (l, r),
          ~attr?,
        );
      | None => []
      };
    };
  };

let term =
    (
      ~refine_sort: (Id.t, Sort.t) => Sort.t=(_, sort) => sort,
      ~syntax: CachedSyntax.t,
      ~font_metrics: FontMetrics.t,
      ~clip_right: option(Point.t)=None,
    ) =>
  term(
    ~refine_sort,
    ~term_data=syntax.term_data,
    ~terms=syntax.terms,
    ~measured=syntax.measured,
    ~font_metrics,
    ~clip_right,
  );

/* Completion-curtailed extent: an incomplete tile's raw term runs to
   wherever the parse absorbed material, but the semantic reading
   (statics, quiver, errors) closes it where the synthesized closer
   lands. When the indicated tile's final missing shard is a true
   closer (convex right), the arm ends at that insertion point — the
   spot the quiver chip marks — instead of the raw extent. A concave-
   right final (in, ->) keeps the raw extent: its term legitimately
   continues past the insertion. No insertion found (e.g. witness
   consumption) falls back to the raw extent. */
/* The lazy completion the clip consumers share: forced only when an
   arm's root tile is actually incomplete. [syntax]: of the frame's
   segment (CompletionQuery.engine_seg). */
let lazy_completion =
    (~root: Sort.t, ~syntax: option(CachedSyntax.t)=?, z: Zipper.t)
    : Lazy.t(CanonicalCompletion.completion_result) =>
  Lazy.from_fun(() =>
    CanonicalCompletion.for_editor(
      ~root,
      CompletionQuery.engine_seg(~syntax?, z),
    )
  );

let completion_clip =
    (
      ~syntax: CachedSyntax.t,
      ~completion: Lazy.t(CanonicalCompletion.completion_result),
      t: Tile.t,
    )
    : option(Point.t) =>
  if (Tile.is_complete(t)) {
    None;
  } else {
    switch (List.last(Tile.right_missing_shards(t))) {
    | None => None
    | Some(sh) =>
      let i = Tile.r_shard(sh);
      switch (snd(Mold.nibs(~index=i, Tile.mold(t))).shape) {
      | Concave(_) => None
      | Convex =>
        let result = Lazy.force(completion);
        let has_shard = (ins: CanonicalCompletion.insertion) =>
          ins.delimiters
          |> List.exists(~f=(d: CanonicalCompletion.delimiter_info) =>
               switch (d.of_shard) {
               | Some((id, j)) => Id.equal(id, t.id) && j == i
               | None => false
               }
             );
        switch (List.find(~f=has_shard, result.insertions)) {
        | None => None
        | Some(ins) =>
          switch (CanonicalCompletion.anchor_point(syntax.measured, ins)) {
          | None => None
          | Some(p) =>
            /* the viz anchor walks left past same-tile pieces, so it
               can sit before the tile's own shards; the extent never
               shrinks inside the tile's present material */
            let own_last =
              Measured.find_shards(
                ~msg="Arms.completion_clip",
                t,
                syntax.measured,
              )
              |> List.map(~f=((_, sm): Shards.shard) => sm.last)
              |> List.fold_left(
                   ~f=
                     (acc, pt: Point.t) =>
                       Point.compare(pt, acc) > 0 ? pt : acc,
                   ~init=p,
                 );
            Some(own_last);
          }
        };
      };
    };
  };

let term_range = (~syntax: CachedSyntax.t, p: Piece.t) => {
  switch (p) {
  | Secondary(_) => None
  | Grout(_)
  | Projector(_)
  | Tile(_) =>
    Option.bind(Id.Map.find(syntax.terms, Piece.id(p)), ~f=t =>
      TermData.extreme_measures(
        Language.Any.rep_id(t),
        syntax.term_data,
        syntax.measured,
      )
    )
  };
};

/* Draws a single simplified arm: a left-convex C/L-shaped bracket spanning
 * the whole term from its first to last point, hooked on both ends, with no
 * shard backing. Used by the refractor decoration and, when the simplified
 * indication setting is on, by the regular term indication. */
let simple_arm =
    (
      ~font_metrics: FontMetrics.t,
      ~rows: Measured.t,
      ~path_cls: list(string),
      (first, last): (Point.t, Point.t),
    )
    : list(Node.t) => {
  let hx = Float.abs(ShardDec.offset_of(Some(Left))); // always left-convex
  let min_col = min_col(~first, ~last, ~rows);
  switch (l_path(~flip=true, ~hx, ~min_col, ~first, ~last)) {
  | Some((orig, path)) => [
      svg(~font_metrics, ~path_cls, (orig, path @ [hook(hx, 1, -1)])),
    ]
  | None => []
  };
};

open Util.WebUtil;

module Errors = {
  /* The nodes drawn for one error/warning id; empty if the id has no
   * on-screen measurements (e.g. inside a fold). */
  let nodes_of_id =
      (
        ~refine_sort: (Id.t, Sort.t) => Sort.t=(_, sort) => sort,
        ~is_warning=false,
        ~simple_indication=false,
        ~font_metrics: FontMetrics.t,
        ~syntax: CachedSyntax.t,
        ~completion: Lazy.t(CanonicalCompletion.completion_result),
        id: Id.t,
      ) =>
    switch (Id.Map.find(syntax.projectors, id)) {
    | Some(p) =>
      /* Special case for projectors as they are not in tile map */
      switch (Measured.find_pr_opt(p, syntax.measured)) {
      | Some(measurement) => [
          ShardDec.simple(
            {
              font_metrics,
              tips: p |> ProjectorCore.shapes |> ShardDec.tips_of_shapes,
              measurement,
            },
            [is_warning ? "warning" : "error"],
          ),
        ]
      | None =>
        /* This is caused by the statics overloading for exercise mode. The overriding
         * Exercise mode statics maps are calculated based on splicing together multiple
         * editors, but error_ids are extracted generically from the statics map, so
         * there may be error holes that don't occur in the editor being rendered */
        []
      }
    | None =>
      switch (TermData.root_tile(id, syntax.term_data)) {
      /* Simplified style: bare term arm (like indication) in the
       * error/warning color, over a strokeless term-shaped backing (the
       * red/orange analog of the probe refractor backing). */
      | Some(t) when simple_indication =>
        switch (term_range(~syntax, Piece.Tile(t))) {
        /* Not measured, e.g. inside a fold (or an exercise-mode editor that
         * doesn't contain the term). Checking the term's two end points is
         * enough for the backing below too: a term's segment is either
         * entirely measured or entirely inside a fold. */
        | None => []
        | Some(range) =>
          let backing =
            switch (TermData.segment(id, syntax.term_data)) {
            | Some(seg) =>
              Highlight.of_segment(
                ~measured=syntax.measured,
                ~shape_map=syntax.shape_map,
                ~font_metrics,
                ~shape_init=Some(Convex),
                ~clss=["simple-backing", is_warning ? "warning" : "error"],
                seg,
              )
            | None => []
            };
          backing
          @ simple_arm(
              ~font_metrics,
              ~rows=syntax.measured,
              ~path_cls=[
                "child-line",
                "simple",
                is_warning ? "warning" : "error",
              ],
              range,
            );
        }
      | Some(t) =>
        let clip_right = completion_clip(~syntax, ~completion, t);
        term(~refine_sort, ~syntax, ~font_metrics, ~clip_right, t);
      | None => []
      }
    };

  let of_ids =
      (
        ~refine_sort: (Id.t, Sort.t) => Sort.t=(_, sort) => sort,
        ~is_warning=false,
        ~simple_indication=false,
        ~font_metrics: FontMetrics.t,
        ~syntax: CachedSyntax.t,
        ~completion: Lazy.t(CanonicalCompletion.completion_result),
        error_ids,
      ) => {
    Swept.next_view(drawings);
    div_c(
      is_warning ? "warnings" : "errors",
      List.map(error_ids, ~f=id =>
        div_c(
          is_warning ? "warnings-piece" : "errors-piece",
          nodes_of_id(
            ~refine_sort,
            ~is_warning,
            ~simple_indication,
            ~font_metrics,
            ~syntax,
            ~completion,
            id,
          ),
        )
      ),
    );
  };
};

module Indicated = {
  let of_piece =
      (
        ~refine_sort: (Id.t, Sort.t) => Sort.t=(_, sort) => sort,
        ~font_metrics: FontMetrics.t,
        ~syntax: CachedSyntax.t,
        ~clip_right: option(Point.t)=None,
        p: Piece.t,
      )
      : list(Node.t) => {
    switch (p) {
    | Grout(_)
    | Secondary(_) => []
    | Projector(p) =>
      switch (Measured.find_pr_opt(p, syntax.measured)) {
      | Some(measurement) => [
          ShardDec.simple(
            {
              font_metrics,
              measurement,
              tips: p |> ProjectorCore.shapes |> ShardDec.tips_of_shapes,
            },
            [
              p.syntax |> Piece.sort |> fst |> Sort.to_string,
              "caret",
              "indicated",
            ],
          ),
        ]
      | None => []
      }
    | Tile(t) as p =>
      if (Piece.is_infix_delimiter_op_prefix(p)) {
        [];
      } else {
        term(~refine_sort, ~font_metrics, ~syntax, ~clip_right, t);
      }
    };
  };

  let indicated_piece =
      (
        ~refine_sort: (Id.t, Sort.t) => Sort.t=(_, sort) => sort,
        ~font_metrics: FontMetrics.t,
        ~syntax: CachedSyntax.t,
        ~completion: Lazy.t(CanonicalCompletion.completion_result),
        z: Zipper.t,
      )
      : list(Node.t) =>
    if (!List.is_empty(z.selection.content)) {
      [];
    } else {
      switch (Indicated.for_decoration(z)) {
      | Some({ piece: Tile(t) as p, _ }) =>
        let clip_right = completion_clip(~syntax, ~completion, t);
        of_piece(~refine_sort, ~font_metrics, ~syntax, ~clip_right, p);
      | Some({ piece: p, _ }) =>
        of_piece(~refine_sort, ~font_metrics, ~syntax, p)
      | None => []
      };
    };

  /* Simplified indication: just the bare term arm (no shard backing), in the
   * same sort-based color as the regular indication arms. */
  let simple_indicated_arm =
      (
        ~refine_sort: (Id.t, Sort.t) => Sort.t=(_, sort) => sort,
        ~font_metrics: FontMetrics.t,
        ~syntax: CachedSyntax.t,
        z: Zipper.t,
      )
      : list(Node.t) =>
    if (!List.is_empty(z.selection.content)) {
      [];
    } else {
      switch (Indicated.for_decoration(z)) {
      | Some({ piece: p, _ }) when !Piece.is_infix_delimiter_op_prefix(p) =>
        let root =
          Option.bind(
            Id.Map.find(syntax.terms, Piece.id(p)),
            ~f=t => {
              let rep_id = Language.Any.rep_id(t);
              Option.map(
                ~f=root => (rep_id, root),
                TermData.root_piece(rep_id, syntax.term_data),
              );
            },
          );
        switch (term_range(~syntax, p), root) {
        | (Some(range), Some((rep_id, root))) =>
          let sort = refine_sort(rep_id, Piece.sort(root) |> fst);
          simple_arm(
            ~font_metrics,
            ~rows=syntax.measured,
            ~path_cls=["child-line", Sort.class_of(sort)],
            range,
          );
        | (Some(_), None)
        | (None, Some(_))
        | (None, None) => []
        };
      | Some(_)
      | None => []
      };
    };

  let term =
      (
        ~refine_sort: (Id.t, Sort.t) => Sort.t=(_, sort) => sort,
        ~simple_indication=false,
        ~font_metrics: FontMetrics.t,
        ~syntax: CachedSyntax.t,
        ~completion: Lazy.t(CanonicalCompletion.completion_result),
        z: Zipper.t,
      ) => {
    let id = Indicated.index(z) |> Option.value(~default=Id.invalid);
    let refractor_kind = ProbePerform.refractor_kind(id, z);
    let base_cls =
      Option.is_some(refractor_kind)
        ? "indication-refractored" : "indication";
    let kind_cls =
      refractor_kind
      |> Option.value_map(~default="", ~f=ProjectorCore.Kind.name);
    let cls =
      String.equal(kind_cls, "") ? base_cls : base_cls ++ " " ++ kind_cls;
    /* Simplified style suppresses the shard hexagons: regular terms get just
     * the bare arm; refractor terms get nothing here, leaving only the
     * simplified arm and backing drawn by Arms.Refractors. */
    let contents =
      switch (simple_indication, refractor_kind) {
      | (false, _) =>
        indicated_piece(~refine_sort, ~font_metrics, ~syntax, ~completion, z)
      | (true, Some(_)) => []
      | (true, None) =>
        simple_indicated_arm(~refine_sort, ~font_metrics, ~syntax, z)
      };
    div_c(cls, contents);
  };
};

module Refractors = {
  let refractor_arms =
      (
        ~id: Id.t,
        ~kind: ProjectorCore.Kind.t,
        ~syntax: CachedSyntax.t,
        ~completion: Lazy.t(CanonicalCompletion.completion_result),
        ~font_metrics: FontMetrics.t,
        ~cls: string,
      ) =>
    switch (Id.Map.find(syntax.term_data, id)) {
    | Some(t) =>
      switch (term_range(~syntax, t.root_piece)) {
      | Some((first, last)) =>
        let last =
          switch (t.root_piece) {
          | Tile(rt) =>
            apply_clip(completion_clip(~syntax, ~completion, rt), last)
          | Grout(_)
          | Projector(_)
          | Secondary(_) => last
          };
        let range = (first, last);
        let sort = Piece.sort(t.root_piece) |> fst;
        let kind_cls = ProjectorCore.Kind.name(kind);
        simple_arm(
          ~font_metrics,
          ~rows=syntax.measured,
          ~path_cls=[
            "child-line",
            cls ++ " " ++ kind_cls,
            Sort.to_string(sort),
          ],
          range,
        );
      | None => []
      }
    | None => []
    };

  let of_zipper =
      (
        ~font_metrics: FontMetrics.t,
        ~syntax: CachedSyntax.t,
        ~completion: Lazy.t(CanonicalCompletion.completion_result),
        z: Zipper.t,
      )
      : list(Node.t) => {
    let armed = ((id, entry: Refractors.entry)) =>
      !
        ProjectorInfo.is_program_value(
          ~tail=z.refractors.tail_target,
          id,
          entry.kind,
          entry.model,
        );
    (
      z.refractors.manuals
      |> List.filter(~f=armed)
      |> List.concat_map(~f=((id, entry: Refractors.entry)) =>
           refractor_arms(
             ~id,
             ~kind=entry.kind,
             ~syntax,
             ~completion,
             ~font_metrics,
             ~cls="manual",
           )
         )
    )
    @ (
      z.refractors.multis.ephemerals
      |> Id.Map.to_alist
      |> List.filter(~f=armed)
      |> List.concat_map(~f=((id, entry: Refractors.entry)) =>
           refractor_arms(
             ~id,
             ~kind=entry.kind,
             ~syntax,
             ~completion,
             ~font_metrics,
             ~cls=
               Haz3lcore.Indicated.index(z) == Some(id)
                 ? "repl-indicated" : "repl",
           )
           @ (
             Haz3lcore.Indicated.index(z) == Some(id)
               ? [
                 Highlight.indicated_refractor(
                   ~measured=syntax.measured,
                   ~shape_map=syntax.shape_map,
                   ~font_metrics,
                   ~kind=entry.kind,
                   TermData.segment(id, syntax.term_data)
                   |> Option.value(~default=[Piece.mk_grout(Convex)]),
                 ),
               ]
               : []
           )
         )
    );
  };

  let all =
      (
        ~font_metrics: FontMetrics.t,
        ~syntax: CachedSyntax.t,
        ~completion: Lazy.t(CanonicalCompletion.completion_result),
        z: Zipper.t,
      ) =>
    div_c("refractors", of_zipper(~font_metrics, ~syntax, ~completion, z));
};
