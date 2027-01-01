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
  assert(tiles != []);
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
let min_col = (~first: Point.t, ~last: Point.t, ~rows: Rows.t): int =>
  min(
    first.col,
    Rows.min_content_start(List.range(first.row, last.row + 1), rows),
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
         assert(l != []);
         assert(r != []);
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
      rows: Rows.t,
      (first, last): (Point.t, Point.t),
    )
    : list(Node.t) =>
  switch (tiles) {
  | [] => []
  /* One shard already spans the term. There are no ends to connect. */
  | [(_, _, [(_, m)])]
      when Point.equal(first, m.origin) && Point.equal(last, m.last) =>
    []
  | [(id, { out: mold_out, _ }, _), ..._] =>
    let sort = refine_sort(id, mold_out);
    let shards = shards_of_tiles(tiles);
    assert(shards != []);
    let path_cls = ["child-line", Sort.class_of(sort)] @ line_clss;
    let hx = Float.abs(ShardDec.offset_of(fst(rep_tips(tiles))));
    let min_col = min_col(~first, ~last, ~rows);
    let shard_rows = Shards.split_by_row(~measurement=snd, shards);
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
      ~paint,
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
              paint(
                ShardDec.{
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

/* This draws the indication decoration for a term, comprising shard
 * decorations and paths between the shards and the edges of the term */
let term =
    (
      ~refine_sort: (Id.t, Sort.t) => Sort.t=(_, sort) => sort,
      ~paint,
      ~font_metrics: FontMetrics.t,
      ~rows: Rows.t,
      ~tiles: tile_data,
      ~line_clss: list(string)=[],
      ~base_clss: option(string)=?,
      range: (Point.t, Point.t),
    )
    : list(Node.t) =>
  shards(~refine_sort, ~paint, ~font_metrics, ~base_clss, tiles)
  @ paths(~refine_sort, tiles, line_clss, font_metrics, rows, range);

/* A projection whose dot and label sit on one row is drawn as one postfix
   shard (concave left, convex right) spanning from the dot through the end of
   the label, rather than an infix dot beside an operand label. */
let projection_postfix =
    (
      ~term_data: TermData.t,
      ~measured: Measured.t,
      id: Id.t,
      dot_mold: Mold.t,
      dot_shards: Shards.t,
    )
    : option(tile_data) =>
  switch (dot_shards, TermData.extreme_measures(id, term_data, measured)) {
  | ([(0, dot_m)], Some((_, term_r)))
      when dot_m.origin.row == term_r.row && dot_m.last.col <= term_r.col =>
    let postfix_mold: Mold.t = {
      ...dot_mold,
      nibs: (
        fst(dot_mold.nibs),
        {
          ...snd(dot_mold.nibs),
          shape: Convex,
        },
      ),
    };
    Some([
      (
        id,
        postfix_mold,
        [
          (
            0,
            {
              origin: dot_m.origin,
              last: term_r,
            },
          ),
        ],
      ),
    ]);
  | ([], _)
  | ([_], _)
  | ([_, _, ..._], _) => None
  };

let is_projection = (any_term: Language.Any.t) =>
  switch (any_term) {
  | Language.Grammar.Exp({ term: Dot(_, _), _ }) => true
  | Typ(ty) =>
    switch (Language.Typ.written_term(ty)) {
    | ProdProjection(_)
    | Path(Select(_)) => true
    /* Only selections and projections introduce a label arm here. */
    | _ => false
    }
  | Exp(_)
  | Pat(_)
  | TPat(_)
  | Rul(_)
  | Drv(_)
  | Mod(_)
  | Sig(_)
  | Hyp(_)
  | MPat(_)
  | Label(_)
  | Any () => false
  };

/* Both the extent and the form ids belong to this representative. */
let representative = (~terms: TermMap.t, tile: Tile.t) => {
  let term = Id.Map.find_exn(terms, tile.id);
  let id = Language.Any.rep_id(term);
  (id, Id.equal(id, tile.id) ? term : Id.Map.find_exn(terms, id));
};

let tiles_of_term = (~term_data, ~measured, (id, any_term)) => {
  let msg = "Arms.tiles_data";
  let of_tile = (id: Id.t) => {
    open OptUtil.Syntax;
    let+ tile = TermData.root_tile(id, term_data);
    (id, Tile.mold(tile), Measured.find_shards(~msg, tile, measured));
  };
  let default = () =>
    any_term |> Language.Any.form_ids |> List.filter_map(~f=of_tile);
  switch (is_projection(any_term) ? of_tile(id) : None) {
  | Some((id, dot_mold, dot_shards)) =>
    switch (
      projection_postfix(~term_data, ~measured, id, dot_mold, dot_shards)
    ) {
    | Some(merged) => merged
    | None => default()
    }
  | None => default()
  };
};

[@for_tests]
let tiles_data = (~term_data, ~terms, ~measured, tile) =>
  tiles_of_term(~term_data, ~measured, representative(~terms, tile));

let term =
    (
      ~refine_sort: (Id.t, Sort.t) => Sort.t=(_, sort) => sort,
      ~term_data: TermData.t,
      ~terms: TermMap.t,
      ~measured: Measured.t,
      ~font_metrics: FontMetrics.t,
      ~paint,
      ~clip_right: option(Point.t)=None,
      tile: Tile.t,
    )
    : list(Node.t) => {
  let (id, any_term) = representative(~terms, tile);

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
      let+ shards = Measured.shards(t.id, measured);
      (t, shards);
    };
    switch (measured_root) {
    | Some((t, tile_shards)) =>
      shards(
        ~refine_sort,
        ~paint,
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
      let tiles = tiles_of_term(~term_data, ~measured, (id, any_term));
      let tiles =
        is_module_or_sig ? List.filter(~f=is_not_semi_tile, tiles) : tiles;
      term(
        ~refine_sort,
        ~font_metrics,
        ~rows=measured.rows,
        ~tiles,
        (l, r),
        ~paint,
      );
    | None => []
    };
  };
};

/* The SVG under a delimiter is a pure function of its dimensions
   and classes. Keep callbacks out of this cache, including on a hit.
   Place the position first so many like warnings hash separately. */
let still_shard =
  Core.Memo.general(
    ~hashable=Core.Hashtbl.Hashable.poly,
    ~cache_size_bound=4096,
    ((measurement, font_metrics, tips, classes)) =>
    ShardDec.simple(
      {
        measurement,
        font_metrics,
        tips,
      },
      classes,
    )
  );

let term =
    (
      ~refine_sort: (Id.t, Sort.t) => Sort.t=(_, sort) => sort,
      ~syntax: CachedSyntax.t,
      ~font_metrics: FontMetrics.t,
      ~clip_right: option(Point.t)=None,
      ~attr: option(list(Attr.t))=?,
      tile: Tile.t,
    ) =>
  /* A literal's endpoints on separate rows cannot describe a single
     rectangular shard. Use the outline that follows its text. */
  if (Option.exists(Tile.single_token(tile), ~f=String.contains(_, '\n'))) {
    if (Measured.is_laid_out(Tile(tile), syntax.measured)) {
      let sort = refine_sort(tile.id, Tile.mold(tile).out);
      Highlight.of_segment(
        ~attr?,
        ~measured=syntax.measured,
        ~shape_map=syntax.shape_map,
        ~font_metrics,
        ~shape_init=Some(Convex),
        ~clss=["indicated", Sort.class_of(sort)],
        [Tile(tile)],
      );
    } else {
      [];
    };
  } else {
    let paint = (dims: ShardDec.shard_dims, classes) =>
      switch (attr) {
      | None
          when
            Measured.for_display(
              syntax.measured,
              syntax.shape_map,
              syntax.refractor_rows,
            ) =>
        still_shard((dims.measurement, dims.font_metrics, dims.tips, classes))
      | _ => ShardDec.simple(~attr?, dims, classes)
      };
    term(
      ~refine_sort,
      ~term_data=syntax.term_data,
      ~terms=syntax.terms,
      ~measured=syntax.measured,
      ~font_metrics,
      ~paint,
      ~clip_right,
      tile,
    );
  };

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
   arm's root tile is actually incomplete. */
let lazy_completion =
    (z: Zipper.t): Lazy.t(CanonicalCompletion.completion_result) =>
  Lazy.from_fun(() =>
    CanonicalCompletion.for_query(
      Zipper.unselect_and_zip(~erase_buffer=true, z),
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
    let id =
      Language.Any.rep_id(Id.Map.find_exn(syntax.terms, Piece.id(p)));
    TermData.extreme_measures(id, syntax.term_data, syntax.measured);
  };
};

/* Draws a single simplified arm: a left-convex C/L-shaped bracket spanning
 * the whole term from its first to last point, hooked on both ends, with no
 * shard backing. Used by the refractor decoration and, when the simplified
 * indication setting is on, by the regular term indication. */
let simple_arm =
    (
      ~font_metrics: FontMetrics.t,
      ~rows: Rows.t,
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
  /* A projection's error covers only the postfix. Start both the backing
     and the arm at this dot, even in a chain or across a line break. */
  let simple_region = (~syntax: CachedSyntax.t, tile: Tile.t) => {
    open OptUtil.Syntax;
    let* range = term_range(~syntax, Tile(tile));
    let* seg = TermData.segment(tile.id, syntax.term_data);
    if (is_projection(Id.Map.find_exn(syntax.terms, tile.id))) {
      let+ dot = Measured.find_opt_by_id(tile.id, syntax.measured);
      let postfix =
        List.drop_while(seg, ~f=p => !Id.equal(Piece.id(p), tile.id));
      ((dot.origin, snd(range)), postfix);
    } else {
      Some((range, seg));
    };
  };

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
      switch (Measured.projector(id, syntax.measured)) {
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
        switch (simple_region(~syntax, t)) {
        | None => []
        | Some((range, seg)) =>
          let backing =
            Highlight.of_segment(
              ~measured=syntax.measured,
              ~shape_map=syntax.shape_map,
              ~font_metrics,
              ~shape_init=Some(Convex),
              ~clss=["simple-backing", is_warning ? "warning" : "error"],
              seg,
            );
          backing
          @ simple_arm(
              ~font_metrics,
              ~rows=syntax.measured.rows,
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
      ) =>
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

let is_program_value = (z: Zipper.t, id: Id.t, entry: Refractors.entry): bool =>
  ProjectorInfo.is_program_value(
    ~tail=z.refractors.tail_target,
    id,
    entry.kind,
    entry.model,
  );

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
              p.syntax |> Piece.sort |> fst |> Sort.class_of,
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
    if (z.selection.content != []) {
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
    if (z.selection.content != []) {
      [];
    } else {
      switch (Indicated.for_decoration(z)) {
      | Some({ piece: p, _ }) when !Piece.is_infix_delimiter_op_prefix(p) =>
        let rep_id =
          Language.Any.rep_id(Id.Map.find_exn(syntax.terms, Piece.id(p)));
        switch (
          term_range(~syntax, p),
          TermData.root_piece(rep_id, syntax.term_data),
        ) {
        | (Some(range), Some(root)) =>
          let sort = refine_sort(rep_id, Piece.sort(root) |> fst);
          simple_arm(
            ~font_metrics,
            ~rows=syntax.measured.rows,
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
    /* The program's value has no arms of its own on the code
       (Refractors.of_zipper), so its term is indicated as any other. */
    let refractor_kind =
      Refractors.entry_at(id, z.refractors)
      |> Option.filter(~f=entry => !is_program_value(z, id, entry))
      |> Option.map(~f=(entry: Refractors.entry) => entry.kind);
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
          ~rows=syntax.measured.rows,
          ~path_cls=[
            "child-line",
            cls ++ " " ++ kind_cls,
            Sort.class_of(sort),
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
    let armed = ((id, entry)) => !is_program_value(z, id, entry);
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
