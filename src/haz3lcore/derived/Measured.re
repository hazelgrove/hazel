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

  let split_by_row = (~measurement, items) =>
    List.group(items, ~break=(a, b) =>
      measurement(a).origin.row != measurement(b).origin.row
    );
};

type local = {
  drawer_shifts: IntMap.t(int),
  tiles: Id.Map.t(Shards.t),
  grout: Id.Map.t(measurement),
  secondary: Id.Map.t(measurement),
  projectors: Id.Map.t(measurement),
  rows: Rows.t,
  piece_rows: list(list(Piece.t)) /* NOTE: sublists are reversed */
};

let empty_local = {
  drawer_shifts: IntMap.empty,
  tiles: Id.Map.empty,
  grout: Id.Map.empty,
  secondary: Id.Map.empty,
  projectors: Id.Map.empty,
  rows: Rows.empty,
  piece_rows: [],
};

/* Keep each tile's shards strictly increasing so both span lookups agree. */
let add_s = (id: Id.t, i: int, m, map) => {
  let rec insert = shards =>
    switch (shards) {
    | [] => [(i, m)]
    | [(j, _), ..._] when i < j => [(i, m), ...shards]
    | [(j, _), ..._] when i == j =>
      failwith(
        "Measured.add_s: duplicate shard index "
        ++ Int.to_string(i)
        ++ " for tile "
        ++ Id.to_string(id),
      )
    | [head, ...tail] => [head, ...insert(tail)]
    };
  {
    ...map,
    tiles:
      Id.Map.update(map.tiles, id, ~f=ms =>
        insert(Option.value(ms, ~default=[]))
      ),
  };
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

let rec add_n_rows =
        (origin: Point.t, shape: Rows.shape, n, map: local): local =>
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

/* Keep a whole measurement for the ordinary pass. In a program a run
   between two line breaks can instead own its own local measurements.
   Moving the run changes its origin once, not every position in it. */
type line = {
  pieces: Segment.t,
  local,
  height: int,
};

module Places = Stdlib.Hashtbl.Make(Id);
type index = {
  outside: local,
  places: Places.t((int, line)),
  owners: Id.Map.t(Id.t),
  shapes: Id.Map.t(ProjectorCore.Shape.t),
  drawers: Id.Map.t(int),
};

type t = {
  index,
  rows: Rows.t,
  piece_rows: list(Segment.t),
};

let plain = (outside: local): t => {
  index: {
    outside,
    places: Places.create(0),
    owners: Id.Map.empty,
    shapes: Id.Map.empty,
    drawers: Id.Map.empty,
  },
  rows: outside.rows,
  piece_rows: outside.piece_rows,
};

let empty = plain(empty_local);
let drawer_shift = (row, m) =>
  IntMap.find_opt(row, m.index.outside.drawer_shifts)
  |> Option.value(~default=0);

/* Inject a missing or incomplete tile for tests of drawing during an edit.
   The supplied positions are absolute, as returned by shards. Keep the
   shared line and all the other measurements intact. */
[@for_tests]
let with_test_shards = (m: t, id, data) => {
  let { index, _ } = m;
  let outside = index.outside;
  let tiles =
    switch (data) {
    | None => Id.Map.remove(outside.tiles, id)
    | Some(data) => Id.Map.set(outside.tiles, ~key=id, ~data)
    };
  {
    ...m,
    index: {
      ...index,
      outside: {
        ...outside,
        tiles,
      },
      owners: Id.Map.remove(index.owners, id),
    },
  };
};

let placed = (id, { index, _ }) =>
  switch (Id.Map.find(index.owners, id)) {
  | None => (0, index.outside)
  | Some(key) =>
    let (start, line) = Places.find(index.places, key);
    (start, line.local);
  };

let at = (start, m: measurement) =>
  start == 0
    ? m
    : {
      origin: {
        ...m.origin,
        row: start + m.origin.row,
      },
      last: {
        ...m.last,
        row: start + m.last.row,
      },
    };

let shards_at = (start, shards) =>
  start == 0 ? shards : List.map(shards, ~f=((i, m)) => (i, at(start, m)));

let shards = (id, map) => {
  let (start, local) = placed(id, map);
  Option.map(Id.Map.find(local.tiles, id), ~f=shards_at(start));
};
let shards = TypingWork.by_id(shards);
let positions = (select, place, { index, _ }) =>
  Places.fold(
    (_, (start, line), acc) =>
      Id.Map.fold(select(line.local), ~init=acc, ~f=(~key, ~data, acc) =>
        [(key, place(start, data)), ...acc]
      ),
    index.places,
    Id.Map.to_alist(select(index.outside)),
  );
let tile_positions = positions((m: local) => m.tiles, shards_at);
let projector_positions = positions((m: local) => m.projectors, at);
let tile_count = ({ index, _ }) =>
  Places.fold(
    (_, (_, line), acc) => acc + Id.Map.length(line.local.tiles),
    index.places,
    Id.Map.length(index.outside.tiles),
  );
let position = (id, t, select) => {
  let (start, local) = placed(id, t);
  Option.map(Id.Map.find(select(local), id), ~f=at(start));
};

let secondary = (id, map) => position(id, map, m => m.secondary);
let projector = (id, map) => position(id, map, m => m.projectors);

let total_rows = (map: t): int => List.length(map.piece_rows);

let line_numbers = (map: t): list(option(int)) =>
  List.folding_map(List.rev(map.piece_rows), ~init=1, ~f=(line, pieces) =>
    switch (pieces) {
    | [] => (line, None)
    | [_, ..._] => (line + 1, Some(line))
    }
  );

let stored_shards = (t: Tile.t, map): option(Shards.t) => shards(t.id, map);
let find_w_opt = (w: Secondary.t, map): option(measurement) =>
  secondary(w.id, map);
let find_g_opt = (g: Grout.t, map): option(measurement) =>
  position(g.id, map, m => m.grout);
let find_pr_opt = (p: Base.projector, map): option(measurement) =>
  projector(p.id, map);

/* A tile and its individual shards share an id. Require exactly the
   indices the piece requests, including those between its ends. */
let requested_shards = (~inconsistent, t: Tile.t, map) => {
  open OptUtil.Syntax;
  let* shards = stored_shards(t, map);
  let find = i => {
    let+ m = List.Assoc.find(shards, i, ~equal=Int.equal);
    (i, m);
  };
  switch (OptUtil.traverse(find, t.shards)) {
  | Some([_, ..._] as requested) => Some(requested)
  | Some([])
  | None => inconsistent(t.id)
  };
};
let find_shards_opt = (t, map) =>
  requested_shards(~inconsistent=_ => None, t, map);
let find_t_opt = (~inconsistent, t, map) => {
  open OptUtil.Syntax;
  let+ shards = requested_shards(~inconsistent, t, map);
  mk_measurement(
    (List.hd_exn(shards) |> snd).origin,
    (List.last_exn(shards) |> snd).last,
  );
};
let lookup = (~inconsistent, p: Piece.t, map) =>
  Piece.get(
    w => find_w_opt(w, map),
    g => find_g_opt(g, map),
    t => find_t_opt(~inconsistent, t, map),
    pr => find_pr_opt(pr, map),
    p,
  );
let find_p_opt = (p, map) => lookup(~inconsistent=_ => None, p, map);

let extent = (first, last, map) => {
  open OptUtil.Syntax;
  let* first = find_p_opt(first, map);
  let+ last = find_p_opt(last, map);
  mk_measurement(first.origin, last.last);
};

/* Raising lookups, for callers that know the piece is measured */
let found = (name: string, ~msg: string, id: Id.t, m: option('a)): 'a =>
  switch (m) {
  | Some(m) => m
  | None =>
    let detail = String.is_empty(msg) ? "" : msg ++ " ";
    failwith(name ++ ": " ++ detail ++ "id: " ++ Id.to_string(id));
  };
let find_shards = (~msg="", t: Tile.t, map): Shards.t =>
  stored_shards(t, map) |> found("find_shards", ~msg, t.id);
let find_w = (~msg="", w: Secondary.t, map): measurement =>
  find_w_opt(w, map) |> found("find_w", ~msg, w.id);
[@for_tests]
let find_g = (~msg="", g: Grout.t, map): measurement =>
  find_g_opt(g, map) |> found("find_g", ~msg, g.id);
let find_p = (~msg="", p: Piece.t, map): measurement => {
  let inconsistent = id =>
    failwith(
      "find_t: inconsistent shard info between tile and map, id: "
      ++ Id.to_string(id),
    );
  lookup(~inconsistent, p, map) |> found("find_p", ~msg, Piece.id(p));
};

/* By the piece's own kind, as a projector and the syntax inside it can share
   an id */
let is_laid_out = (p: Piece.t, map: t): bool => {
  let (_, map) = placed(Piece.id(p), map);
  Piece.get(
    w => Id.Map.mem(map.secondary, w.id),
    g => Id.Map.mem(map.grout, g.id),
    t => Id.Map.mem(map.tiles, t.id),
    p => Id.Map.mem(map.projectors, p.id),
    p,
  );
};
let find_local = (id: Id.t, map: local): option(measurement) => {
  switch (Id.Map.find(map.secondary, id)) {
  | Some(m) => Some(m)
  | None =>
    switch (Id.Map.find(map.grout, id)) {
    | Some(m) => Some(m)
    | None =>
      switch (Id.Map.find(map.tiles, id)) {
      /* add_s keeps the shards in index order. */
      | Some([(_, first), ..._] as shards) =>
        Some(
          mk_measurement(first.origin, (List.last_exn(shards) |> snd).last),
        )
      | Some([]) => None
      | None => Id.Map.find(map.projectors, id)
      }
    }
  };
};

let find_opt_by_id = (id, t) => {
  let (start, map) = placed(id, t);
  Option.map(find_local(id, map), ~f=at(start));
};

/* The line index already contains exactly the ids it placed.
   Checking visibility needs neither their coordinates nor the line. */
let has_id = (id, { index, _ }) =>
  Id.Map.mem(index.owners, id)
  || Option.is_some(find_local(id, index.outside));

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
  map: local,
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
      ~take=?,
      ~top_level=true,
      seg: Segment.t,
      shape_map: Id.Map.t(ProjectorCore.Shape.t),
      refractor_rows: Id.Map.t(int),
    )
    : local => {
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
      (shape: Rows.shape, origin: Point.t, map: local, size: Point.t) => {
    let last = Point.add(origin, size);
    let map = add_n_rows(origin, shape, size.row, map);
    (mk_measurement(origin, last), map);
  };

  /* Measure a piece that stays on its row; records no row shapes */
  let calc_inline = (origin: Point.t, map: local, size: Point.t) => {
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
      switch (take) {
      | Some(take) when Piece.is_linebreak(hd) =>
        after_break(~top_level, acc, tl, take)
      | _ => go(~top_level, acc, tl)
      };
    }
  and after_break = (~top_level, acc: measure_acc, seg, take) =>
    /* A drawer on a newline belongs to the following row. Measure
       that row with its incoming height instead of starting at zero. */
    switch (DeferredLinebreaks.drawers^ > 0 ? None : take(acc.pos.row, seg)) {
    | None => go(~top_level, acc, seg)
    | Some((line, rest)) =>
      let start = acc.pos.row;
      /* A reused line's drawer offsets are relative to the line, like
         its row shapes. Only the row keys move when a prefix grows. */
      IntMap.iter(
        (r, n) => shifts := IntMap.add(start + r, n, shifts^),
        line.local.drawer_shifts,
      );
      let map = {
        ...acc.map,
        rows:
          Rows.fold(
            (r, shape, rows) => Rows.add(start + r, shape, rows),
            line.local.rows,
            acc.map.rows,
          ),
        piece_rows: line.local.piece_rows @ acc.map.piece_rows,
      };
      let acc = {
        ...acc,
        map,
        pos: Point.mk(~row=start + line.height, ~col=0),
      };
      after_break(~top_level, acc, rest, take);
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
    map: empty_local,
    row_content: empty_row_content_,
  };
  let map = go(~top_level, initial_acc, seg).map;
  IntMap.is_empty(shifts^)
    ? map
    : {
      ...map,
      drawer_shifts: shifts^,
    };
};

/* A real line break consumes the deferred rows and resets both the
   column and the content bounds. The following pieces up to and
   including the next such break can be measured at (0,0). Enter
   multi-line children instead of making the enclosing module one run. */
let between_breaks = (drawers, seg) => {
  let rec loop = (rev, rest) =>
    switch (rest) {
    | [] => None
    | [p, ...tail] when Piece.is_linebreak(p) =>
      /* This line would leave state for the next row. Let the
         enclosing measurement consume the break and queue the drawer. */
      Id.Map.mem(drawers, Piece.id(p))
        ? None : Some((List.rev_append(rev, [p]), tail))
    | [Piece.Tile(t), ..._]
        when
          List.exists(
            t.children,
            ~f=Segment.exists_deep(~f=Piece.is_linebreak),
          ) =>
      None
    | [p, ...tail] => loop([p, ...rev], tail)
    };
  loop([], seg);
};

let rec past = (line, seg) =>
  switch (line, seg) {
  | ([], _) => Some(seg)
  | ([a, ...line], [b, ...seg])
      when Segment.shared_piece(a, b) || Poly.equal(a, b) =>
    past(line, seg)
  | _ => None
  };

/* Match the complete run, even in a secondary display that uses the
   program measurement to show only a fragment. */
let line_at = (seg, { index, _ }) =>
  switch (seg) {
  | [] => None
  | [p, ..._] =>
    Option.bind(Places.find_opt(index.places, Piece.id(p)), ~f=((_, line)) =>
      Option.map(past(line.pieces, seg), ~f=tail => (line, tail))
    )
  };
let pieces = line => line.pieces;
let single_row = line => line.height == 1;

/* A read-only view can pass different shapes from the editor. */
let for_display = ({ index, _ }, shapes, drawers) =>
  Places.length(index.places) > 0
  && (
    phys_equal(shapes, index.shapes)
    || Id.Map.equal(Poly.equal, shapes, index.shapes)
  )
  && (
    phys_equal(drawers, index.drawers)
    || Id.Map.equal(Int.equal, drawers, index.drawers)
  );

let each_id = (local: local, f) => {
  Id.Map.iter_keys(local.tiles, ~f);
  Id.Map.iter_keys(local.grout, ~f);
  Id.Map.iter_keys(local.secondary, ~f);
  Id.Map.iter_keys(local.projectors, ~f);
};

let unchanged = (before, after, keys) =>
  phys_equal(before, after)
  || Id.Map.for_alli(keys, ~f=(~key, ~data as _) =>
       Poly.equal(Id.Map.find(before, key), Id.Map.find(after, key))
     );

exception Shared_id;

/* Losing a bracket can change the form of every following let while
   leaving the same ids on each line. The positions are new. The index
   from id to line need only change where the membership did. */
let same_ids = (a: local, b: local) => {
  let same = (x, y) => Id.Map.equal((_, _) => true, x, y);
  same(a.tiles, b.tiles)
  && same(a.secondary, b.secondary)
  && same(a.projectors, b.projectors)
  && same(a.grout, b.grout);
};

let index_lines = (old, places, retained, added) => {
  let owners = ref(old.owners);
  let drop = line =>
    each_id(line.local, id => owners := Id.Map.remove(owners^, id));
  /* Release all former owners before installing any new ones: a piece
     can move from one edited line to another in either direction. */
  let changed =
    if (retained == 0 || retained == Places.length(old.places)) {
      added;
    } else {
      Places.iter(
        (key, (_, line)) =>
          if (!Places.mem(places, key)) {
            drop(line);
          },
        old.places,
      );
      List.filter(added, ~f=((key, line)) =>
        switch (Places.find_opt(old.places, key)) {
        | None => true
        | Some((_, was)) when same_ids(was.local, line.local) => false
        | Some((_, was)) =>
          drop(was);
          true;
        }
      );
    };
  let install = add =>
    List.iter(changed, ~f=((key, line)) =>
      each_id(line.local, id => add(id, key))
    );
  if (retained == 0) {
    /* With no surviving row there is no old index to share. Build
       the new one once, rejecting shared ids as on an update. */
    let fresh = ref([]);
    install((id, key) => fresh := [(id, key), ...fresh^]);
    switch (Id.Map.of_unique_keys(fresh^)) {
    | Some(index) => index
    | None => raise(Shared_id)
    };
  } else {
    install((id, key) =>
      switch (Id.Map.add(owners^, ~key=id, ~data=key)) {
      | `Ok(index) => owners := index
      | `Duplicate => raise(Shared_id)
      }
    );
    owners^;
  };
};

/* One origin per measured run. Keep the owning run for each id, so
   scrolling a suffix down by a row does not reindex its pieces. */
let program = (~previous, seg, shapes, drawers) => {
  let old = previous.index;
  let places = Places.create(32);
  let added = ref([]);
  let retained = ref(0);
  let line = (key, seg) =>
    switch (line_at(seg, previous)) {
    | Some((found, _)) as existing
        when
          unchanged(old.shapes, shapes, found.local.projectors)
          && unchanged(old.drawers, drawers, found.local.tiles)
          && unchanged(old.drawers, drawers, found.local.projectors)
          && unchanged(old.drawers, drawers, found.local.secondary)
          && unchanged(old.drawers, drawers, found.local.grout) =>
      incr(retained);
      existing;
    | _ =>
      Option.map(
        between_breaks(drawers, seg),
        ~f=((pieces, rest)) => {
          let local =
            of_segment_inner(~top_level=false, pieces, shapes, drawers);
          let line = {
            pieces,
            local,
            height: List.length(local.piece_rows),
          };
          added := [(key, line), ...added^];
          (line, rest);
        },
      )
    };
  let take = (row, seg) =>
    switch (seg) {
    | [] => None
    | [p, ..._] =>
      let key = Piece.id(p);
      Option.map(
        line(key, seg),
        ~f=((line, rest)) => {
          if (Places.mem(places, key)) {
            raise(Shared_id);
          };
          Places.add(places, key, (row, line));
          (line, rest);
        },
      );
    };
  try({
    let outside = of_segment_inner(~take, seg, shapes, drawers);
    let owners = index_lines(old, places, retained^, added^);
    if (!Id.Map.is_empty(owners)) {
      each_id(outside, id =>
        if (Id.Map.mem(owners, id)) {
          raise(Shared_id);
        }
      );
    };
    {
      index: {
        outside,
        owners,
        places,
        shapes,
        drawers,
      },
      rows: outside.rows,
      piece_rows: outside.piece_rows,
    };
  }) {
  /* Shards of one id in different runs need the one ordered shard map. */
  | Shared_id => plain(of_segment_inner(seg, shapes, drawers))
  };
};

/* Separate LRU caches so small, high-churn callers (ProbeProj sample
   values, ProjectorView snippets, CodeViewable, Printer) cannot evict
   the main editor's whole-program measurement. Each memo keys on all
   three arguments: memoizing the curried of_segment_inner cached only
   its partial application on the segment (and, unbounded, kept every
   segment it saw alive), so every call measured again. */

/* Keep a screen of snippets and probe values warm without retaining
   hundreds of whole programs measured by the printer and editor. */
let small_cache_bound = 256;

/* Give each component its own hash budget so shape or refractor changes on
   the same segment still separate. */
let measurement_hash = ((seg, shape_map, refractor_rows)) =>
  Stdlib.Hashtbl.(
    hash((hash(seg), hash(shape_map), hash(refractor_rows)))
  );

let measure = ((seg, shape_map, refractor_rows)) =>
  plain(of_segment_inner(seg, shape_map, refractor_rows));

let of_segment_memo =
  BoundedMemo.by_size(
    ~hash=measurement_hash,
    ~small=small_cache_bound,
    ~large=8,
    ~is_large=((seg, _, _), _) => Segment.has_more_pieces(~than=500, seg),
    measure,
  );

/* Dedicated small bound for whole-program measurements (CachedSyntax):
   holds active editors (e.g. multi-cell exercises) and recent states
   without retaining large maps indefinitely, and is isolated from
   small-caller churn above. */
let program_cache_bound = 16;

/* Each editor supplies its own last layout to build a missing entry.
   It is a hint, never part of the key or retained in the cache. */

let of_program_memo =
  BoundedMemo.general(~hash=measurement_hash, ~bound=program_cache_bound, _ =>
    ref(None)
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
      ~previous=empty,
      seg: Segment.t,
      shape_map: Id.Map.t(ProjectorCore.Shape.t),
      refractor_rows: Id.Map.t(int),
    )
    : t => {
  let slot = of_program_memo((seg, shape_map, refractor_rows));
  switch (slot^) {
  | Some(m) => m
  | None =>
    let m = program(~previous, seg, shape_map, refractor_rows);
    slot := Some(m);
    m;
  };
};

/* Width in characters of row at measurement.origin */
let start_row_width = (measurement: measurement, measured: t): int =>
  switch (IntMap.find_opt(measurement.origin.row, measured.rows)) {
  | None => 0
  | Some(row) => row.max_col
  };
