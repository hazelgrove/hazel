open Util;
open Point;

module Point = Point;

[@deriving (show({ with_path: false }), sexp, yojson)]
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
};

module Shards = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type shard = (int, measurement);
  [@deriving (show({ with_path: false }), sexp, yojson)]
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

type t = {
  tiles: Id.Map.t(Shards.t),
  grout: Id.Map.t(measurement),
  secondary: Id.Map.t(measurement),
  projectors: Id.Map.t(measurement),
  rows: Rows.t,
  drawer_shifts: IntMap.t(int),
  piece_rows: list(list(Piece.t)) /* NOTE: sublists are reversed */
};

let empty = {
  tiles: Id.Map.empty,
  grout: Id.Map.empty,
  secondary: Id.Map.empty,
  projectors: Id.Map.empty,
  rows: Rows.empty,
  drawer_shifts: IntMap.empty,
  piece_rows: [],
};

let drawer_shift = (row, m) =>
  IntMap.find_opt(row, m.drawer_shifts) |> Option.value(~default=0);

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

let line_numbers = (map: t): list(option(int)) =>
  List.folding_map(List.rev(map.piece_rows), ~init=1, ~f=(line, pieces) =>
    switch (pieces) {
    | [] => (line, None)
    | [_, ..._] => (line + 1, Some(line))
    }
  );

let find_shards = (~msg="", t: Tile.t, map) =>
  try(Id.Map.find_exn(map.tiles, t.id)) {
  | _ => failwith("find_shards: " ++ msg)
  };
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
let find_p = (~msg="", p: Piece.t, map): measurement =>
  try(
    p
    |> Piece.get(
         w => find_w(w, map),
         g => find_g(g, map),
         t => find_t(t, map),
         p => find_pr(p, map),
       )
  ) {
  | _ => failwith("find_p: " ++ msg ++ "id: " ++ Id.to_string(p |> Piece.id))
  };

/* By the piece's own kind, as a projector and the syntax inside it can share
   an id */
let is_laid_out = (p: Piece.t, map: t): bool =>
  Piece.get(
    w => Id.Map.mem(map.secondary, w.id),
    g => Id.Map.mem(map.grout, g.id),
    t => Id.Map.mem(map.tiles, t.id),
    p => Id.Map.mem(map.projectors, p.id),
    p,
  );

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
  /* A tall projector belongs to the source. A drawer goes below it.
     Keep the tallest of each on a row. A block continues the text on
     its last row, so earlier rows' drawers must wait for the newline. */
  let tabs = ref(0);
  let drawers = ref(0);
  let before_blocks = ref(0);

  let consume = (): int => {
    let ret = tabs^ + before_blocks^ + drawers^;
    tabs := 0;
    before_blocks := 0;
    drawers := 0;
    ret;
  };

  /* Defer until after a whole piece, including its children. A probed
     expression can end on a hole or a projector as well as a tile. */
  let after_piece = (rows, piece) =>
    Option.iter(Id.Map.find(rows, Piece.id(piece)), ~f=n =>
      drawers := max(n, drawers^)
    );

  let of_projector =
      (p: Base.projector, shape_map: Id.Map.t(ProjectorShape.t)): Point.t => {
    let shape = ProjectorCore.Shape.Map.lookup(p.id, shape_map);
    let row =
      switch (shape.vertical) {
      | Inline
      | Block(0) => 0
      | Tab(num_lb) =>
        tabs := max(num_lb, tabs^);
        0;
      | Block(num_lb) =>
        let span = max(num_lb, tabs^);
        tabs := 0;
        before_blocks := before_blocks^ + drawers^;
        drawers := 0;
        span;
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
      seg: Segment.t,
      shape_map: Id.Map.t(ProjectorCore.Shape.t),
      refractor_rows: Id.Map.t(int),
    )
    : t => {
  module DeferredLinebreaks = MkDeferredLinebreaks();
  let has_drawers = !Id.Map.is_empty(refractor_rows);

  /* Only a projector can push a drawer away from the next row. Record
     the displacement here, where we know the whole line's height. */
  let shifts = ref(IntMap.empty);
  let pending = ref([]);
  let finish_line = row => {
    open DeferredLinebreaks;
    if (tabs^ > 0 || before_blocks^ > 0) {
      let shift = (origin, earlier) =>
        shifts := IntMap.add(origin, row - origin + tabs^ + earlier, shifts^);
      if (drawers^ > 0) {
        shift(row, before_blocks^);
      };
      List.iter(pending^, ~f=((origin, earlier)) => shift(origin, earlier));
      pending := [];
    };
    of_secondary();
  };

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

  /* A token with embedded line breaks contributes content to each
     row it spans. Its measurement and the row index used to place a
     probe must cover the same rows. */
  let add_text = (acc: measure_acc, piece: Piece.t, token) => {
    let rec add_lines = (acc: measure_acc, lines) =>
      switch (lines) {
      | [] => acc
      | [line, ...rest] =>
        let size = Point.mk(~row=0, ~col=Token.columns(line));
        let pos = Point.add(acc.pos, size);
        let row_content = update_row_content_(acc.row_content, acc.pos, size);
        let seg = [piece, ...acc.seg];
        switch (rest) {
        | [] => {
            ...acc,
            pos,
            row_content,
            seg,
          }
        | _ =>
          let num_rows = finish_line(pos.row);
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
    add_lines(acc, String.split(token, ~on='\n'));
  };

  let add_shard = (acc: measure_acc, t: Tile.t, idx: int): measure_acc => {
    let token = Tile.token(t, idx);
    let size = Token.bounding_box(token);
    let piece = Piece.Tile(shardify(t, idx));
    if (size.row == 0) {
      let (measure, map) = calc_inline(acc.pos, acc.map, size);
      {
        seg: [piece, ...acc.seg],
        pos: measure.last,
        map: add_s(t.id, idx, measure, map),
        row_content: update_row_content_(acc.row_content, acc.pos, size),
      };
    } else {
      let result = add_text(acc, piece, token);
      {
        ...result,
        map:
          add_s(t.id, idx, mk_measurement(acc.pos, result.pos), result.map),
      };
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

  let add_projector = (acc: measure_acc, pr: Base.projector): measure_acc => {
    let earlier = DeferredLinebreaks.before_blocks^;
    let size = DeferredLinebreaks.of_projector(pr, shape_map);
    if (earlier < DeferredLinebreaks.before_blocks^) {
      pending := [(acc.pos.row, earlier), ...pending^];
    };
    if (size.row == 0) {
      /* Inline projector - stays on current row */
      let (measure, map) = calc_inline(acc.pos, acc.map, size);
      {
        seg: [Piece.Projector(pr), ...acc.seg],
        pos: measure.last,
        map: add_pr(pr, measure, map),
        row_content: update_row_content_(acc.row_content, acc.pos, size),
      };
    } else {
      /* Multi-line projector - finishes current row, adds new rows */
      let row_shape = shape_of_row_content_(acc.row_content, acc.pos.col);
      let (measure, map) =
        calc_with_shape(row_shape, acc.pos, acc.map, size);
      let map =
        add_piece_row(acc.pos.row, [Piece.Projector(pr), ...acc.seg], map);
      let map = add_n_empty_piece_rows(size.row - 1, map);
      {
        seg: [],
        pos: measure.last,
        map: add_pr(pr, measure, map),
        row_content: empty_row_content_,
      };
    };
  };

  let add_secondary = (acc: measure_acc, w: Secondary.t): measure_acc =>
    if (Secondary.is_linebreak(w)) {
      /* Linebreak: finish current row with its shape, start new row */
      let num_rows = finish_line(acc.pos.row);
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
      let result =
        add_text(acc, Piece.Secondary(w), Secondary.get_string(w.content));
      {
        ...result,
        map: add_w(w, mk_measurement(acc.pos, result.pos), result.map),
      };
    };

  let add_top_level = (acc: measure_acc, ~top_level: bool): measure_acc => {
    let map =
      top_level
        ? {
          let g = finish_line(acc.pos.row);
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

  let rec go =
          (~top_level: bool, acc: measure_acc, seg: Segment.t): measure_acc =>
    switch (seg) {
    | [] => add_top_level(~top_level, acc)
    | [hd, ...tl] =>
      let acc = of_piece(acc, hd);
      if (has_drawers) {
        DeferredLinebreaks.after_piece(refractor_rows, hd);
      };
      go(~top_level, acc, tl);
    }
  and of_piece = (acc: measure_acc, p: Piece.t): measure_acc =>
    switch (p) {
    | Secondary(w) => add_secondary(acc, w)
    | Grout(g) => add_grout(acc, g)
    | Projector(p) => add_projector(acc, p)
    | Tile(t) =>
      Aba.fold_left(
        add_shard(acc, t),
        (acc, seg) => add_shard(go(~top_level=false, acc, seg), t),
        Aba.mk(t.shards, t.children),
      )
    };
  let initial_acc = {
    seg: [],
    pos: Point.zero,
    map: empty,
    row_content: empty_row_content_,
  };
  let map = go(~top_level=true, initial_acc, seg).map;
  IntMap.is_empty(shifts^)
    ? map
    : {
      ...map,
      drawer_shifts: shifts^,
    };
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
  Core.Memo.general(
    ~hashable=Core.Hashtbl.Hashable.poly,
    ~cache_size_bound=small_cache_bound,
    ((seg, shape_map, refractor_rows)) =>
    of_segment_inner(seg, shape_map, refractor_rows)
  );

/* Dedicated small bound for whole-program measurements (CachedSyntax):
   holds active editors (e.g. multi-cell exercises) and recent states
   without retaining large maps indefinitely, and is isolated from
   small-caller churn above. */
let program_cache_bound = 16;

/* Give each component its own hash budget so shape or refractor changes on
   the same segment still separate. */
let of_program_memo =
  BoundedMemo.general(
    ~hash=
      ((seg, shape_map, refractor_rows)) =>
        Stdlib.Hashtbl.(
          hash((hash(seg), hash(shape_map), hash(refractor_rows)))
        ),
    ~bound=program_cache_bound,
    ((seg, shape_map, refractor_rows)) =>
      of_segment_inner(seg, shape_map, refractor_rows),
  );

let of_segment =
    (
      seg: Segment.t,
      shape_map: Id.Map.t(ProjectorCore.Shape.t),
      refractor_rows: Id.Map.t(int),
    )
    : t =>
  /* Indentation is real whitespace in the segment, so no indent map
   * or single-line flag is needed here. */
  of_segment_memo((seg, shape_map, refractor_rows));

let of_program_segment =
    (
      seg: Segment.t,
      shape_map: Id.Map.t(ProjectorCore.Shape.t),
      refractor_rows: Id.Map.t(int),
    )
    : t =>
  of_program_memo((seg, shape_map, refractor_rows));

/* Width in characters of row at measurement.origin */
let start_row_width = (measurement: measurement, measured: t): int =>
  switch (IntMap.find_opt(measurement.origin.row, measured.rows)) {
  | None => 0
  | Some(row) => row.max_col
  };
