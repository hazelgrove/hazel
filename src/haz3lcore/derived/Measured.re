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

/* Each measurement fills fresh tables. Once a line is published we
   only read its positions, including when it moves to another row.
   Only the map of line owners needs persistent updates across edits.
   Id.t is a sixteen-byte string. The standard table compares those
   same bytes and avoids a hash callback on each position. */
module Places = Stdlib.Hashtbl;

/* Projector continuations are the only rows with no number. Record them
   when appending the rows, in the same reverse order as piece_rows. */
type numbering = {
  count: int,
  skipped: list(int),
};

type local = {
  numbering,
  tiles: Places.t(Id.t, Shards.t),
  grout: Places.t(Id.t, measurement),
  secondary: Places.t(Id.t, measurement),
  projectors: Places.t(Id.t, measurement),
  rows: Rows.t,
  piece_rows: list(list(Piece.t)) /* NOTE: sublists are reversed */
};

let empty_local = () => {
  numbering: {
    count: 0,
    skipped: [],
  },
  tiles: Places.create(1),
  grout: Places.create(1),
  secondary: Places.create(1),
  projectors: Places.create(1),
  rows: Rows.empty,
  piece_rows: [],
};

let add_s = (id: Id.t, i: int, m, map) => {
  let shards =
    switch (Places.find_opt(map.tiles, id)) {
    | None => [(i, m)]
    | Some(ms) =>
      List.sort([(i, m), ...ms], ~compare=((i, _), (j, _)) =>
        Int.compare(i, j)
      )
    };
  Places.replace(map.tiles, id, shards);
  map;
};

let add_g = (g: Grout.t, m, map) => {
  Places.replace(map.grout, g.id, m);
  map;
};
let add_w = (w: Secondary.t, m, map) => {
  Places.replace(map.secondary, w.id, m);
  map;
};
let add_pr = (p: Base.projector, m, map) => {
  Places.replace(map.projectors, p.id, m);
  map;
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

let add_piece_row = (seg: list(Piece.t), map) => {
  let { count, skipped } = map.numbering;
  let skipped = List.is_empty(seg) ? [count, ...skipped] : skipped;
  {
    ...map,
    numbering: {
      count: count + 1,
      skipped,
    },
    piece_rows: [seg, ...map.piece_rows],
  };
};

let rec add_n_empty_piece_rows = (n: int, map) =>
  n <= 0 ? map : add_n_empty_piece_rows(n - 1, add_piece_row([], map));

/* Keep a whole measurement for the ordinary pass. In a program a run
   between two line breaks can instead own its own local measurements.
   Moving the run changes its origin once, not every position in it. */
type line = {
  pieces: Segment.t,
  local,
};

type index = {
  outside: local,
  places: Places.t(Id.t, (int, line)),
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

let empty = plain(empty_local());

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
  Option.map(Places.find_opt(local.tiles, id), ~f=shards_at(start));
};
/* Only callers enumerating positions need id order within each run.
   Places.replace gives one binding per id. */
let ordered_tiles = positions =>
  Places.fold((id, data, acc) => [(id, data), ...acc], positions, [])
  |> Id.Map.of_unique_keys
  |> Option.value_exn;

let tile_positions = ({ index, _ }) =>
  Places.fold(
    (_, (start, line), acc) =>
      Id.Map.fold(
        ordered_tiles(line.local.tiles), ~init=acc, ~f=(~key, ~data, acc) =>
        [(key, shards_at(start, data)), ...acc]
      ),
    index.places,
    Id.Map.to_alist(ordered_tiles(index.outside.tiles)),
  );
let tile_count = ({ index, _ }) =>
  Places.fold(
    (_, (_, line), acc) => acc + Places.length(line.local.tiles),
    index.places,
    Places.length(index.outside.tiles),
  );
let position = (id, t, select) => {
  let (start, local) = placed(id, t);
  Option.map(Places.find_opt(select(local), id), ~f=at(start));
};

let secondary = (id, map) => position(id, map, m => m.secondary);
let projector = (id, map) => position(id, map, m => m.projectors);

let numbering = (map: t) => map.index.outside.numbering;
let total_rows = (map: t): int => numbering(map).count;

/* The gutter and problem list share one numbering. No pieces are kept
   by the result, even if all their spellings change on the next edit. */
let numbers = PhysMemo.create();
let line_numbers = (map: t): list(option(int)) =>
  PhysMemo.find_or_add(numbers, numbering(map), ~compute=() =>
    List.folding_map(List.rev(map.piece_rows), ~init=1, ~f=(line, pieces) =>
      switch (pieces) {
      | [] => (line, None)
      | [_, ..._] => (line + 1, Some(line))
      }
    )
  );

let find_shards = (~msg="", t: Tile.t, map) =>
  Option.value_exn(~message="find_shards: " ++ msg, shards(t.id, map));
let find_w = (~msg="", w: Secondary.t, map): measurement =>
  Option.value_exn(~message="find_w: " ++ msg, secondary(w.id, map));
let find_g = (~msg="", g: Grout.t, map): measurement =>
  Option.value_exn(
    ~message="find_g: " ++ msg,
    position(g.id, map, m => m.grout),
  );
let find_pr = (~msg="", p: Base.projector, map): measurement =>
  Option.value_exn(~message="find_pr: " ++ msg, projector(p.id, map));
let find_pr_opt = (p: Base.projector, map) => projector(p.id, map);

// returns the measurement spanning the whole tile
let find_t = (t: Tile.t, map): measurement => {
  let shards = find_shards(t, map);
  let msg = "find_t: inconsistent shards between tile and map";
  let first = ListUtil.assoc_err(Tile.l_shard(t), shards, msg);
  let last = ListUtil.assoc_err(Tile.r_shard(t), shards, msg);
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
  /* Missing pieces and missing shards raise different exceptions.
     Report both with the id of the piece the caller tried to locate. */
  | _ => failwith("find_p: " ++ msg ++ "id: " ++ Id.to_string(p |> Piece.id))
  };

/* By the piece's own kind, as a projector and the syntax inside it can share
   an id */
let is_laid_out = (p: Piece.t, map: t): bool => {
  let (_, map) = placed(Piece.id(p), map);
  Piece.get(
    w => Places.mem(map.secondary, w.id),
    g => Places.mem(map.grout, g.id),
    t => Places.mem(map.tiles, t.id),
    p => Places.mem(map.projectors, p.id),
    p,
  );
};
let find_local = (id: Id.t, map: local): option(measurement) => {
  switch (Places.find_opt(map.secondary, id)) {
  | Some(m) => Some(m)
  | None =>
    switch (Places.find_opt(map.grout, id)) {
    | Some(m) => Some(m)
    | None =>
      switch (Places.find_opt(map.tiles, id)) {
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
      | None => Places.find_opt(map.projectors, id)
      }
    }
  };
};

/* Ownership already proves a position exists, even when the line has
   moved. Outside those runs use the ordinary local lookup. */
let has_id = ({ index, _ }, id) =>
  Id.Map.mem(index.owners, id)
  || Option.is_some(find_local(id, index.outside));

let find_opt_by_id = (id, t) => {
  let (start, map) = placed(id, t);
  Option.map(find_local(id, map), ~f=at(start));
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
      ~take=?,
      ~top_level=true,
      seg: Segment.t,
      shape_map: Id.Map.t(ProjectorCore.Shape.t),
      refractor_rows: Id.Map.t(int),
    )
    : local => {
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
          let num_rows = DeferredLinebreaks.of_secondary();
          let shape = shape_of_row_content_(row_content, pos.col);
          let map =
            acc.map
            |> add_n_rows(pos, shape, num_rows)
            |> add_piece_row(seg)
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
    let size = DeferredLinebreaks.of_projector(pr, shape_map);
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
      let map = add_piece_row([Piece.Projector(pr), ...acc.seg], map);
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
      let num_rows = DeferredLinebreaks.of_secondary();
      let row_shape = shape_of_row_content_(acc.row_content, acc.pos.col);
      let size = Point.mk(~row=num_rows, ~col=0 - acc.pos.col);
      let (measure, map) =
        calc_with_shape(row_shape, acc.pos, acc.map, size);
      let map =
        add_piece_row(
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
          let g = DeferredLinebreaks.of_secondary();
          let row_shape = shape_of_row_content_(acc.row_content, acc.pos.col);
          add_n_rows(acc.pos, row_shape, g, acc.map)
          |> add_piece_row(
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
      switch (take) {
      | Some(take) when Piece.is_linebreak(hd) =>
        after_break(~top_level, acc, tl, take)
      | _ => go(~top_level, acc, tl)
      };
    }
  and after_break = (~top_level, acc: measure_acc, seg, take) =>
    switch (take(acc.pos.row, seg)) {
    | None => go(~top_level, acc, seg)
    | Some((line, rest)) =>
      let start = acc.pos.row;
      let map = {
        ...acc.map,
        rows:
          Rows.fold(
            (r, shape, rows) => Rows.add(start + r, shape, rows),
            line.local.rows,
            acc.map.rows,
          ),
        numbering: {
          count: acc.map.numbering.count + line.local.numbering.count,
          skipped:
            List.map(line.local.numbering.skipped, ~f=r => start + r)
            @ acc.map.numbering.skipped,
        },
        piece_rows: line.local.piece_rows @ acc.map.piece_rows,
      };
      let acc = {
        ...acc,
        map,
        pos: Point.mk(~row=start + line.local.numbering.count, ~col=0),
      };
      after_break(~top_level, acc, rest, take);
    }
  and of_piece = (acc: measure_acc, p: Piece.t): measure_acc =>
    switch (p) {
    | Secondary(w) => add_secondary(acc, w)
    | Grout(g) => add_grout(acc, g)
    | Projector(p) => add_projector(acc, p)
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
    };
  let initial_acc = {
    seg: [],
    pos: Point.zero,
    map: empty_local(),
    row_content: empty_row_content_,
  };
  go(~top_level, initial_acc, seg).map;
};

/* A real line break consumes the deferred rows and resets both the
   column and the content bounds. The following pieces up to and
   including the next such break can be measured at (0,0). Enter
   multi-line children instead of making the enclosing module one run. */
let between_breaks = seg => {
  let rec loop = (rev, rest) =>
    switch (rest) {
    | [] => None
    | [p, ...tail] when Piece.is_linebreak(p) =>
      Some((List.rev_append(rev, [p]), tail))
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
let has_projector = line => Places.length(line.local.projectors) > 0;

/* Selection ids may belong to different lines, or to the outer segment. */
let by_line = ({ index, _ }, ids) => {
  let groups =
    List.fold(ids, ~init=Id.Map.empty, ~f=(acc, id) =>
      switch (Id.Map.find(index.owners, id)) {
      | None => acc
      | Some(key) => Id.Map.add_multi(acc, ~key, ~data=id)
      }
    );
  line =>
    List.is_empty(ids)
      ? [] : Id.Map.find_multi(groups, Piece.id(List.hd_exn(line.pieces)));
};
let line_height = line => line.local.numbering.count;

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

let each_key = (positions, f) =>
  if (Places.length(positions) > 0) {
    Places.iter((id, _) => f(id), positions);
  };

let each_id = (local: local, f) => {
  each_key(local.tiles, f);
  each_key(local.grout, f);
  each_key(local.secondary, f);
  each_key(local.projectors, f);
};

let all_keys = (positions, f) =>
  Places.fold((id, _, ok) => ok && f(id), positions, true);

let unchanged = (before, after, keys) =>
  phys_equal(before, after)
  || all_keys(keys, key =>
       Poly.equal(Id.Map.find(before, key), Id.Map.find(after, key))
     );

exception Shared_id;

/* Losing a bracket can change the form of every following let while
   leaving the same ids on each line. The positions are new. The index
   from id to line need only change where the membership did. */
let same_ids = (a: local, b: local) => {
  let same = (x, y) =>
    Places.length(x) == Places.length(y) && all_keys(x, Places.mem(y));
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
          && unchanged(old.drawers, drawers, found.local.tiles) =>
      incr(retained);
      existing;
    | _ =>
      Option.map(
        between_breaks(seg),
        ~f=((pieces, rest)) => {
          let local =
            of_segment_inner(~top_level=false, pieces, shapes, drawers);
          let line = {
            pieces,
            local,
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
    let outside =
      Poly.equal(outside.numbering, old.outside.numbering)
        ? {
          ...outside,
          numbering: old.outside.numbering,
        }
        : outside;
    let owners = index_lines(old, places, retained^, added^);
    /* A few saved lines in a nested definition can leave most ids
       outside. In a chain of definitions the opposite is true. In
       either case, look up only the smaller side of each pair. */
    let disjoint = positions =>
      if (Places.length(positions) < Id.Map.length(owners)) {
        each_key(positions, id =>
          if (Id.Map.mem(owners, id)) {
            raise(Shared_id);
          }
        );
      } else {
        Id.Map.iter_keys(owners, ~f=id =>
          if (Places.mem(positions, id)) {
            raise(Shared_id);
          }
        );
      };
    disjoint(outside.tiles);
    disjoint(outside.grout);
    disjoint(outside.secondary);
    disjoint(outside.projectors);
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
    plain(of_segment_inner(seg, shape_map, refractor_rows))
  );

/* Dedicated small bound for whole-program measurements (CachedSyntax):
   holds active editors (e.g. multi-cell exercises) and recent states
   without retaining large maps indefinitely, and is isolated from
   small-caller churn above. */
let program_cache_bound = 16;

/* Each editor supplies its own last layout to build a missing entry.
   It is a hint, never part of the key or retained in the cache. */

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
    _ => ref(None),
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
