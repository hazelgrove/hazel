open Util;
open Point;

module Point = Point;

[@deriving (show({with_path: false}), sexp, yojson)]
type measurement = {
  origin: Point.t,
  last: Point.t,
};

let mk_measurement = (origin: Point.t, last: Point.t): measurement => {
  origin,
  last,
};

/* Internal comment newlines reset the column, unlike Point.add. Deferred
   projector rows belong at the first newline and are included in m.last. */
let point_in_token = (m: measurement, token: string, count: int): Point.t =>
  if (!String.contains(token, '\n')) {
    Point.add(
      m.origin,
      Point.mk(~row=0, ~col=Token.prefix_columns(token, count)),
    );
  } else {
    let (prefix, _) = Token.split_nth(token, count);
    let lines = String.split(prefix, ~on='\n');
    let row = List.length(lines) - 1;
    let extra = m.last.row - m.origin.row - StringUtil.num_linebreaks(token);
    {
      row: m.origin.row + row + (row == 0 ? 0 : max(0, extra)),
      col:
        (row == 0 ? m.origin.col : 0) + Token.columns(List.last_exn(lines)),
    };
  };

module Rows = {
  include IntMap;
  /* content_start: column of first non-whitespace piece on row
   * content_end: column after last non-whitespace piece on row
   * max_col: absolute rightmost column (including whitespace)
   * For all-whitespace rows: content_start = max_col, content_end = 0 */
  type shape = {
    content_start: col,
    content_end: col,
    max_col: col,
  };
  type t = IntMap.t(shape);

  let min_content_start = (rs: list(row), map: t) =>
    rs
    |> List.map(~f=r => find(r, map).content_start)
    |> List.fold_left(~f=min, ~init=Int.max_value);

  let max_content_end = (rs: list(row), map: t) =>
    rs
    |> List.map(~f=r => find(r, map).content_end)
    |> List.fold_left(~f=max, ~init=0);
};

module Shards = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type shard = (int, measurement);
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = list(shard);

  // elements of returned list are nonempty
  let rec split_by_row: t => list(t) =
    fun
    | [] => []
    | [hd, ...tl] =>
      switch (split_by_row(tl)) {
      | [] => [[hd]]
      | [row, ...rows] =>
        snd(List.hd_exn(row)).origin.row == snd(hd).origin.row
          ? [[hd, ...row], ...rows] : [[hd], row, ...rows]
      };
};

/* Intrinsic geometric info about a splice. The splice's content is
 * measured in its own coordinate frame (origin = (0,0)); the [size] is
 * the bounding box of that content. Pieces inside the splice are stored
 * in the top-level [t] maps with their splice-local coordinates (piece
 * ids are globally unique so this does not collide with outer pieces). */
[@deriving (show({with_path: false}), sexp, yojson)]
type splice_info = {size: Point.t};

type t = {
  tiles: Id.Map.t(Shards.t),
  grout: Id.Map.t(measurement),
  secondary: Id.Map.t(measurement),
  projectors: Id.Map.t(measurement),
  /* Intrinsic size and parent info for each splice, keyed by splice id. */
  splices: Id.Map.t(splice_info),
  rows: Rows.t,
  piece_rows: list(list(Piece.t)) /* NOTE: sublists are reversed */
};

let empty = {
  tiles: Id.Map.empty,
  grout: Id.Map.empty,
  secondary: Id.Map.empty,
  projectors: Id.Map.empty,
  splices: Id.Map.empty,
  rows: Rows.empty,
  piece_rows: [],
};

let add_s = (id: Id.t, i: int, m, map) => {
  ...map,
  tiles:
    map.tiles
    |> Id.Map.change(
         _,
         id,
         ~f=
           fun
           | None => Some([(i, m)])
           | Some(ms) =>
             Some(
               [(i, m), ...ms]
               |> List.sort(~compare=((i, _), (j, _)) => Int.compare(i, j)),
             ),
       ),
};

let add_g = (g: Grout.t, m, map) => {
  ...map,
  grout: map.grout |> Id.Map.set(~key=g.id, ~data=m),
};
let add_w = (w: Secondary.t, m, map) => {
  ...map,
  secondary: map.secondary |> Id.Map.set(~key=w.id, ~data=m),
};
let add_pr = (p: Base.projector, m, map) => {
  ...map,
  projectors: map.projectors |> Id.Map.set(~key=p.id, ~data=m),
};

let add_splice_info = (s: Base.splice, info: splice_info, map) => {
  ...map,
  splices: Id.Map.set(map.splices, ~key=s.id, ~data=info),
};

/* Merge the splice-local inner map (measurements of pieces inside a splice)
 * into the top-level map. Splice-local pieces are stored with their local
 * coordinates; because piece ids are globally unique, these do not
 * collide with outer entries. [rows] and [piece_rows] from the inner
 * map are discarded (they belong to the splice's coordinate frame). */
let merge_inner = (inner: t, outer: t): t => {
  let join = (a, b) =>
    Id.Map.merge_skewed(a, b, ~combine=(~key as _, _, v2) => v2);
  {
    tiles: join(outer.tiles, inner.tiles),
    grout: join(outer.grout, inner.grout),
    secondary: join(outer.secondary, inner.secondary),
    projectors: join(outer.projectors, inner.projectors),
    splices: join(outer.splices, inner.splices),
    rows: outer.rows,
    piece_rows: outer.piece_rows,
  };
};

let add_row = (row: int, shape: Rows.shape, map) => {
  ...map,
  rows: Rows.add(row, shape, map.rows),
};

let rec add_n_rows = (origin: Point.t, shape: Rows.shape, n, map: t): t =>
  switch (n) {
  | 0 => map
  | _ =>
    map
    |> add_n_rows(origin, shape, n - 1)
    |> add_row(origin.row + n - 1, shape)
  };

let add_piece_row = (_row: int, seg: list(Piece.t), map) => {
  ...map,
  piece_rows: [seg, ...map.piece_rows],
};

let add_empty_piece_rows = map => {
  ...map,
  piece_rows: [[], ...map.piece_rows],
};

let rec add_n_empty_piece_rows = (n: int, map) =>
  n <= 0 ? map : add_n_empty_piece_rows(n - 1, add_empty_piece_rows(map));

let total_rows = (map: t): int => List.length(map.piece_rows);

let find_shards = (~msg="", t: Tile.t, map) =>
  try(Id.Map.find_exn(map.tiles, t.id)) {
  | _ => failwith("find_shards: " ++ msg)
  };
let find_shards_opt = (t: Tile.t, map) => Id.Map.find(map.tiles, t.id);
let find_w = (~msg="", w: Secondary.t, map): measurement =>
  try(Id.Map.find_exn(map.secondary, w.id)) {
  | _ => failwith("find_w: " ++ msg)
  };
let find_g = (~msg="", g: Grout.t, map): measurement =>
  try(Id.Map.find_exn(map.grout, g.id)) {
  | _ => failwith("find_g: " ++ msg)
  };
let find_pr = (~msg="", p: Base.projector, map): measurement =>
  try(Id.Map.find_exn(map.projectors, p.id)) {
  | _ => failwith("find_g: " ++ msg)
  };
let find_pr_opt = (p: Base.projector, map): option(measurement) =>
  Id.Map.find(map.projectors, p.id);
// returns the measurement spanning the whole tile
let find_t = (t: Tile.t, map): measurement => {
  let shards = find_shards(t, map);
  let (first, last) =
    try({
      let first = ListUtil.assoc_err(Tile.l_shard(t), shards, "find_t");
      let last = ListUtil.assoc_err(Tile.r_shard(t), shards, "find_t");
      (first, last);
    }) {
    | _ => failwith("find_t: inconsistent shard infor between tile and map")
    };
  {
    origin: first.origin,
    last: last.last,
  };
};
let find_splice_info = (~msg="", s: Base.splice, map): splice_info =>
  try(Id.Map.find_exn(map.splices, s.id)) {
  | _ => failwith("find_splice_info: " ++ msg)
  };
let find_splice_info_opt = (s: Base.splice, map): option(splice_info) =>
  Id.Map.find(map.splices, s.id);

/* Whether the splice [sid] was measured anywhere within this map's
 * segment (including recursively inside other splices). */
let has_splice_info = (sid: Id.t, map): bool => Id.Map.mem(map.splices, sid);

/* A splice consumes zero width in its parent's coordinate frame; its
 * intrinsic size is recorded separately in [map.splices] and the splice's
 * actual on-screen placement is decided by its parent projector's view.
 * The exception is a splice measured inline (nested in another splice's
 * content: see the Splice case of [of_segment_inner]), whose whole extent
 * is recorded in [map.grout] by its id, so a caret beside it has a place:
 * at (0, 0) the click and arrow scans gave up at the pane's first cell. */
let find_splice_placeholder = (s: Base.splice, map): measurement =>
  switch (Id.Map.find(map.grout, s.id)) {
  | Some(m) => m
  | None => {
      origin: Point.zero,
      last: Point.zero,
    }
  };

let find_p = (~msg="", p: Piece.t, map): measurement =>
  try(
    p
    |> Piece.get(
         w => find_w(w, map),
         g => find_g(g, map),
         t => find_t(t, map),
         p => find_pr(p, map),
         s => find_splice_placeholder(s, map),
       )
  ) {
  | _ => failwith("find_p: " ++ msg ++ "id: " ++ Id.to_string(p |> Piece.id))
  };

let find_opt_by_id = (id: Id.t, map: t): option(measurement) => {
  switch (Id.Map.find(map.secondary, id)) {
  | Some(m) => Some(m)
  | None =>
    switch (Id.Map.find(map.grout, id)) {
    | Some(m) => Some(m)
    | None =>
      switch (Id.Map.find(map.tiles, id)) {
      | Some(shards) =>
        let first =
          ListUtil.assoc_err(
            List.hd_exn(shards) |> fst,
            shards,
            "find_by_id",
          );
        let last =
          ListUtil.assoc_err(
            List.last_exn(shards) |> fst,
            shards,
            "find_by_id",
          );
        Some({
          origin: first.origin,
          last: last.last,
        });
      | None => Id.Map.find(map.projectors, id)
      }
    }
  };
};

/* Like [find_by_id] but without the warning: for membership tests
 * where absence is an expected answer, not an anomaly. */
let find_by_id_quiet = find_opt_by_id;

let find_by_id = (id: Id.t, map: t): option(measurement) => {
  let m = find_opt_by_id(id, map);
  if (Option.is_none(m)) {
    printf("Measured.WARNING: id %s not found", Id.to_string(id));
  };
  m;
};

/* Content bounds of the row currently being measured */
type row_content_ = {
  start_opt: option(int), /* column of first non-whitespace, None if none yet */
  end_col: int /* column after last non-whitespace */
};

type measure_acc = {
  seg: Segment.t, /* pieces accumulated on current row (reversed) */
  pos: Point.t,
  map: t,
  row_content: row_content_,
};

let empty_row_content_: row_content_ = {
  start_opt: None,
  end_col: 0,
};

/* Extend content bounds; call only for non-whitespace pieces */
let update_row_content_ =
    (rc: row_content_, origin: Point.t, size: Point.t): row_content_ => {
  let col = origin.col;
  let end_col = col + size.col;
  {
    start_opt:
      switch (rc.start_opt) {
      | None => Some(col)
      | Some(c) => Some(min(c, col))
      },
    end_col: max(rc.end_col, end_col),
  };
};

let shape_of_row_content_ = (rc: row_content_, max_col: int): Rows.shape => {
  content_start:
    Option.value(rc.start_opt, ~default=max_col /* all whitespace row */),
  content_end: rc.end_col,
  max_col,
};

module MkDeferredLinebreaks = () => {
  /* Tab projectors add linebreaks after the end of the line
     the begin on. This keeps track of these deffered linebreaks
     until the next (real) linebreak is reached */

  let lbs: ref(int) = ref(0);

  let consume = (): int => {
    let ret = lbs^;
    lbs := 0;
    ret;
  };

  let update = (num_lb: int): unit => lbs := max(num_lb, lbs^);

  let of_projector =
      (p: Base.projector, shape_map: Id.Map.t(ProjectorShape.t)): Point.t => {
    let shape = ProjectorCore.Shape.Map.lookup(p.id, shape_map);
    let row =
      switch (shape.vertical) {
      | Inline
      | Block(0) => 0
      | Tab(num_lb) =>
        update(num_lb);
        0;
      | Block(num_lb) => max(num_lb, consume())
      };
    {
      col: shape.horizontal,
      row,
    };
  };

  let of_secondary = (): int => 1 + consume();
};

let of_segment_inner =
    (
      ~in_splice=false,
      seg: Segment.t,
      shape_map: Id.Map.t(ProjectorCore.Shape.t),
      refractor_rows: Id.Map.t(int),
    )
    : t => {
  module DeferredLinebreaks = MkDeferredLinebreaks();

  let shardify = (t: Tile.t, idx: int): Tile.t => {
    {
      ...t,
      shards: [idx],
      children: [],
    };
  };

  /* Measure a piece, recording `shape` for each row it spans */
  let calc_with_shape =
      (shape: Rows.shape, origin: Point.t, map: t, size: Point.t) => {
    let last = Point.add(origin, size);
    let map = add_n_rows(origin, shape, size.row, map);
    (mk_measurement(origin, last), map);
  };

  /* Measure a piece that stays on its row; records no row shapes */
  let calc_inline = (origin: Point.t, map: t, size: Point.t) => {
    let last = Point.add(origin, size);
    (mk_measurement(origin, last), map);
  };

  let add_shard = (acc: measure_acc, t: Tile.t, idx: int): measure_acc => {
    let size = Token.bounding_box(Tile.token(t, idx));
    let (measure, map) = calc_inline(acc.pos, acc.map, size);
    {
      seg: [Piece.Tile(shardify(t, idx)), ...acc.seg],
      pos: measure.last,
      map: add_s(t.id, idx, measure, map),
      row_content: update_row_content_(acc.row_content, acc.pos, size),
    };
  };

  let add_grout = (acc: measure_acc, g: Grout.t): measure_acc => {
    let size = Point.mk(~row=0, ~col=1);
    let (measure, map) = calc_inline(acc.pos, acc.map, size);
    {
      seg: [Piece.Grout(g), ...acc.seg],
      pos: measure.last,
      map: add_g(g, measure, map),
      row_content: update_row_content_(acc.row_content, acc.pos, size),
    };
  };

  let add_secondary = (acc: measure_acc, w: Secondary.t): measure_acc =>
    if (Secondary.is_linebreak(w)) {
      /* Linebreak: finish current row with its shape, start new row */
      let num_rows = DeferredLinebreaks.of_secondary();
      let row_shape = shape_of_row_content_(acc.row_content, acc.pos.col);
      let size = Point.mk(~row=num_rows, ~col=0 - acc.pos.col);
      let (measure, map) =
        calc_with_shape(row_shape, acc.pos, acc.map, size);
      let map =
        add_piece_row(
          acc.pos.row,
          acc.seg @ [Piece.Secondary(Secondary.mk_newline(Id.mk()))],
          map,
        ); /* NOTE: These linebreaks don't actually occur in the surface syntax */
      let map =
        num_rows == 0 ? map : add_n_empty_piece_rows(num_rows - 1, map);
      {
        seg: [],
        pos: measure.last,
        map: add_w(w, measure, map),
        row_content: empty_row_content_,
      };
    } else if (Secondary.is_space(w)) {
      /* Space: add to segment but don't update content bounds */
      let size = Point.mk(~row=0, ~col=Secondary.columns(w));
      let (measure, map) = calc_inline(acc.pos, acc.map, size);
      {
        seg: [Piece.Secondary(w), ...acc.seg],
        pos: measure.last,
        map: add_w(w, measure, map),
        row_content: acc.row_content,
      };
    } else {
      /* A comment contributes real content on every line it spans. Keep
         the same piece in each row so row consumers can see the comment. */
      let lines = String.split(Secondary.get_string(w.content), ~on='\n');
      let rec add_lines = (acc: measure_acc, lines) =>
        switch (lines) {
        | [] => acc
        | [line, ...rest] =>
          let size = Point.mk(~row=0, ~col=Token.columns(line));
          let pos = Point.add(acc.pos, size);
          let row_content =
            update_row_content_(acc.row_content, acc.pos, size);
          let seg = [Piece.Secondary(w), ...acc.seg];
          switch (rest) {
          | [] => {
              ...acc,
              pos,
              row_content,
              seg,
            }
          | _ =>
            let num_rows = DeferredLinebreaks.of_secondary();
            let shape = shape_of_row_content_(row_content, pos.col);
            let map =
              acc.map
              |> add_n_rows(pos, shape, num_rows)
              |> add_piece_row(pos.row, seg)
              |> add_n_empty_piece_rows(num_rows - 1);
            add_lines(
              {
                seg: [],
                pos: Point.mk(~row=pos.row + num_rows, ~col=0),
                map,
                row_content: empty_row_content_,
              },
              rest,
            );
          };
        };
      let result = add_lines(acc, lines);
      {
        ...result,
        map: add_w(w, mk_measurement(acc.pos, result.pos), result.map),
      };
    };

  let add_top_level = (acc: measure_acc, ~top_level: bool): measure_acc => {
    let map =
      top_level
        ? {
          let g = DeferredLinebreaks.of_secondary();
          let row_shape = shape_of_row_content_(acc.row_content, acc.pos.col);
          add_n_rows(acc.pos, row_shape, g, acc.map)
          |> add_piece_row(
               acc.pos.row,
               acc.seg @ [Piece.Secondary(Secondary.mk_newline(Id.mk()))], /* NOTE: These linebreaks don't actually occur in the surface syntax */
               _,
             )
          |> add_n_empty_piece_rows(g - 1);
        }
        : acc.map;
    {
      ...acc,
      map,
    };
  };

  /* How many splices' content [go] is inside: see the Splice case. */
  let splice_depth = ref(in_splice ? 1 : 0);

  let initial_acc = {
    seg: [],
    pos: Point.zero,
    map: empty,
    row_content: empty_row_content_,
  };

  let rec go =
          (~top_level: bool, acc: measure_acc, seg: Segment.t): measure_acc =>
    switch (seg) {
    | [] => add_top_level(~top_level, acc)
    | [hd, ...tl] => go(~top_level, of_piece(acc, hd), tl)
    }
  and of_piece = (acc: measure_acc, p: Piece.t): measure_acc =>
    switch (p) {
    | Secondary(w) => add_secondary(acc, w)
    | Grout(g) => add_grout(acc, g)
    | Projector(p) => add_projector(acc, p)
    | Splice(s) when splice_depth^ > 0 =>
      /* A splice inside another splice's content: a livelit's cell, in
       * the pane that shows the livelit's own syntax under its GUI
       * (ProjectorPerform.ToggleSyntax), where the whole use is one
       * splice. Nothing draws it elsewhere -- the pane's editor prints
       * it inline, as its text -- so it is measured inline too. Measured
       * as zero width, every caret, click and outline after it on its
       * row landed that many columns short. Its size is still recorded,
       * for the GUI's splice_size. */
      let start = acc.pos;
      let acc = go(~top_level=false, acc, s.content);
      let last = acc.pos;
      let size =
        Point.{
          row: last.row - start.row,
          col: last.row == start.row ? last.col - start.col : last.col,
        };
      let map = {
        ...acc.map,
        grout:
          Id.Map.set(
            acc.map.grout,
            ~key=s.id,
            ~data=mk_measurement(start, last),
          ),
      };
      {
        ...acc,
        map: add_splice_info(s, {size: size}, map),
      };
    | Splice(s) =>
      /* A Splice appearing directly in the outer segment (not inside a
       * projector) consumes zero width at its position. Its interior is
       * still measured for completeness so clicks inside the splice have
       * valid targets. */
      {
        ...acc,
        map: measure_splice(s, acc.map),
      }
    | Tile(t) =>
      /* Fold before updating the counter: a refractor's deferred rows
       * belong at the linebreak after the tile's last shard, not at any
       * linebreak inside the tile. */
      let acc =
        Aba.fold_left(
          add_shard(acc, t),
          (acc, seg) => add_shard(go(~top_level=false, acc, seg), t),
          Aba.mk(t.shards, t.children),
        );
      switch (Id.Map.find(refractor_rows, t.id)) {
      | Some(n) =>
        DeferredLinebreaks.update(n) |> ignore;
        ();
      | None => ()
      };
      acc;
    }
  and add_projector = (acc: measure_acc, pr: Base.projector): measure_acc => {
    let size = DeferredLinebreaks.of_projector(pr, shape_map);
    /* Walk the projector's syntax looking for Splice children: measure
     * each splice's content in its own coordinate frame (origin = 0,0),
     * merge the resulting piece measurements back into the outer map,
     * and record the splice's intrinsic size. Non-splice pieces inside
     * the projector are not rendered inline, so they are left unmeasured. */
    let with_splices = map => measure_splices_in(pr.syntax, map);
    if (size.row == 0) {
      /* Inline projector - stays on current row */
      let (measure, map) = calc_inline(acc.pos, acc.map, size);
      {
        seg: [Piece.Projector(pr), ...acc.seg],
        pos: measure.last,
        map: add_pr(pr, measure, map) |> with_splices,
        row_content: update_row_content_(acc.row_content, acc.pos, size),
      };
    } else {
      /* Multi-line projector - finishes current row, adds new rows */
      let row_shape = shape_of_row_content_(acc.row_content, acc.pos.col);
      let (measure, map) =
        calc_with_shape(row_shape, acc.pos, acc.map, size);
      /* [calc_with_shape] records the spanned rows' max_col as the
       * projector's left edge -- right for linebreaks, whose origin is the
       * line's end, but a block projector extends [size.col] further.
       * Re-record its rows with the block's right edge so end-of-line
       * consumers (offside probe/projector views, end-of-row arms) clear
       * the block instead of anchoring at its left edge. */
      let right = acc.pos.col + size.col;
      let map =
        List.init(size.row, ~f=i => i)
        |> List.fold(
             ~init=map,
             ~f=(map, i) =>
               add_row(
                 acc.pos.row + i,
                 i == 0
                   ? {
                     ...row_shape,
                     content_end: max(row_shape.content_end, right),
                     max_col: right,
                   }
                   : {
                     content_start: acc.pos.col,
                     content_end: right,
                     max_col: right,
                   },
                 map,
               ),
           );
      let map =
        add_piece_row(acc.pos.row, [Piece.Projector(pr), ...acc.seg], map);
      let map = add_n_empty_piece_rows(size.row - 1, map);
      {
        seg: [],
        pos: measure.last,
        map: add_pr(pr, measure, map) |> with_splices,
        row_content: empty_row_content_,
      };
    };
  }
  /* Measure a splice's content in its own coordinate frame (origin 0,0).
   * Returns the outer map augmented with the splice's inner piece
   * measurements and the splice's intrinsic size. */
  and measure_splice = (s: Base.splice, outer: t): t => {
    incr(splice_depth);
    let {pos: last, map: inner, _} =
      go(~top_level=false, initial_acc, s.content);
    decr(splice_depth);
    let outer = merge_inner(inner, outer);
    /* The intrinsic size is the content's bounding box: [last] alone
     * would report the END POINT (the last line's width), understating
     * multi-line content whose longest line is not its last. The inner
     * rows map has each linebreak-terminated line's end column; the
     * final line has no linebreak, so [last.col] covers it. */
    let size =
      Point.{
        row: last.row,
        col:
          List.fold(
            Rows.bindings(inner.rows),
            ~init=last.col,
            ~f=(acc, (_, shape: Rows.shape)) =>
            max(acc, shape.max_col)
          ),
      };
    add_splice_info(s, {size: size}, outer);
  }
  /* Scan a projector's syntax for Splice children and measure each.
   * Splices may sit inside tile children (e.g. a list literal whose
   * items are splices), so recurse through tiles like [splice_sizes]. */
  and measure_splices_in = (syntax: Segment.t, map: t): t =>
    List.fold(syntax, ~init=map, ~f=(map, p: Piece.t) =>
      switch (p) {
      | Splice(s) => measure_splice(s, map)
      | Projector(pr) => measure_splices_in(pr.syntax, map)
      | Tile(t) =>
        List.fold(t.children, ~init=map, ~f=(map, child) =>
          measure_splices_in(child, map)
        )
      | Grout(_)
      | Secondary(_) => map
      }
    );
  go(~top_level=true, initial_acc, seg).map;
};

/* Separate LRU caches so small, high-churn callers (ProbeProj sample
   values, ProjectorView snippets, CodeViewable, Printer) cannot evict
   the main editor's whole-program measurement. Each memo keys on all
   three arguments: memoizing the curried of_segment_inner cached only
   its partial application on the segment (and, unbounded, kept every
   segment it saw alive), so every call measured again. */

/* Generous bound for small callers: a probe-heavy program can render
   dozens of distinct sample values and snippets on screen at once, so
   a 16-entry cache thrashes every render. 256 keeps typical screens
   warm while bounding memory across long editing sessions. */
let small_cache_bound = 256;

let of_segment_memo =
  Core.Memo.general(~hashable=Core.Hashtbl.Hashable.poly,
    ~cache_size_bound=small_cache_bound, ((seg, shape_map, refractor_rows)) =>
    of_segment_inner(~in_splice=false, seg, shape_map, refractor_rows)
  );

/* Dedicated small bound for whole-program measurements (CachedSyntax):
   holds active editors (e.g. multi-cell exercises) and recent states
   without retaining large maps indefinitely, and is isolated from
   small-caller churn above. */
let program_cache_bound = 16;

let of_program_memo =
  Core.Memo.general(~hashable=Core.Hashtbl.Hashable.poly,
    ~cache_size_bound=program_cache_bound, ((seg, shape_map, refractor_rows)) =>
    of_segment_inner(~in_splice=false, seg, shape_map, refractor_rows)
  );

let of_segment =
    (
      /* [seg] is a splice's content, measured in its own frame
         (CachedSyntax.mk_splice_map): a splice nested in it is inline. */
      ~in_splice=false,
      seg: Segment.t,
      shape_map: Id.Map.t(ProjectorCore.Shape.t),
      refractor_rows: Id.Map.t(int),
    )
    : t =>
  /* Indentation is real whitespace in the segment, so no indent map
   * or single-line flag is needed here. */
  in_splice
    ? of_segment_inner(~in_splice=true, seg, shape_map, refractor_rows)
    : of_segment_memo((seg, shape_map, refractor_rows));

let of_program_segment =
    (
      seg: Segment.t,
      shape_map: Id.Map.t(ProjectorCore.Shape.t),
      refractor_rows: Id.Map.t(int),
    )
    : t =>
  of_program_memo((seg, shape_map, refractor_rows));

/* Index of the last measured row (0 for empty/single-row content). */
let last_row = (m: t): int =>
  m.rows
  |> Rows.bindings
  |> List.fold(~init=0, ~f=(acc, (r, _)) => max(acc, r));

/* Width in characters of row at measurement.origin */
let start_row_width = (measurement: measurement, measured: t): int =>
  switch (IntMap.find_opt(measurement.origin.row, measured.rows)) {
  | None => 0
  | Some(row) => row.max_col
  };

/* Compute the bounding box of a segment measured from the origin (0,0).
 * Returns a Point.t where row is the number of linebreaks and col is
 * the max column reached on the last row. Useful for computing splice
 * sizes independently of the parent segment's layout.
 *
 * [shape_map] supplies placeholder shapes for projectors inside the
 * segment; without it, nested projectors measure as if inline. */
let segment_bbox =
    (~shape_map=ProjectorCore.Shape.Map.empty, seg: Segment.t): Point.t => {
  /* A splice's content: a splice nested in it is inline (of_segment). */
  let m = of_segment_inner(~in_splice=true, seg, shape_map, Id.Map.empty);
  let rows = m.rows |> Rows.bindings;
  switch (rows) {
  | [] => Point.zero
  | _ =>
    /* Bounding box: the widest of ALL rows, not the last row's width —
     * a multi-line segment ending in a short line is still as wide as
     * its longest line. */
    let max_row = List.fold(rows, ~init=0, ~f=(r, (k, _)) => max(r, k));
    let col =
      List.fold(rows, ~init=0, ~f=(acc, (_, shape: Rows.shape)) =>
        max(acc, shape.max_col)
      );
    {
      row: max_row,
      col,
    };
  };
};

/* Pre-pass that walks [seg] (potentially recursing into projectors and
 * splices) and returns a map from splice id to intrinsic size. This is
 * intended to be used before the full Measured map is computed, e.g.
 * when projectors need splice sizes at placeholder-time to size the
 * shape they leave for themselves in the base editor. */
let rec splice_sizes = (seg: Segment.t): Id.Map.t(Point.t) => {
  let join = (a, b) =>
    Id.Map.merge_skewed(a, b, ~combine=(~key as _, _, v2) => v2);
  List.fold(seg, ~init=Id.Map.empty, ~f=(acc, p: Piece.t) =>
    switch (p) {
    | Base.Splice(s) =>
      let size = segment_bbox(s.content);
      let acc = Id.Map.set(acc, ~key=s.id, ~data=size);
      join(acc, splice_sizes(s.content));
    | Base.Projector(pr) => join(acc, splice_sizes(pr.syntax))
    | Base.Tile(t) =>
      List.fold(t.children, ~init=acc, ~f=(acc, child) =>
        join(acc, splice_sizes(child))
      )
    | _ => acc
    }
  );
};

let splice_size_of = (sizes: Id.Map.t(Point.t), id: Id.t): Point.t =>
  switch (Id.Map.find(sizes, id)) {
  | Some(p) => p
  | None => Point.zero
  };
