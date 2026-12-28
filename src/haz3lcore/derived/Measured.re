open Util;
open Point;
open Poly;

module Point = Point;

module IdTbl = Stdlib.Hashtbl.Make(Id);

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

  let max_content_end = (rs: list(row), map: t) =>
    rs
    |> List.map(~f=r => find(r, map).content_end)
    |> List.fold_left(~f=max, ~init=0);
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

/* the measurement of ONE CHUNK, rows counted from its own top */
type flat = {
  tiles: Id.Map.t(Shards.t),
  grout: Id.Map.t(measurement),
  secondary: Id.Map.t(measurement),
  projectors: Id.Map.t(measurement),
  rows: Rows.t,
  piece_rows: list(list(Piece.t)) /* NOTE: sublists are reversed */
};

let empty_flat = {
  tiles: Id.Map.empty,
  grout: Id.Map.empty,
  secondary: Id.Map.empty,
  projectors: Id.Map.empty,
  rows: Rows.empty,
  piece_rows: [],
};

/* what a chunk holds, in order: whole pieces, and single shards of the
   tiles a module item splits between its head and foot (their children
   lie in the chunks between) */
type token =
  | Whole(Piece.t)
  | Shard(Tile.t, int);

let token_id = (tok: token): Id.t =>
  switch (tok) {
  | Whole(p) => Piece.id(p)
  | Shard(t, _) => t.id
  };

/* Whole pieces use the same rule as Segment.same_pieces. For a
   shard the children are measured in the intervening chunks. */
let token_eq = (a: token, b: token): bool =>
  switch (a, b) {
  | (Whole(p), Whole(q)) => Piece.identical(p, q)
  | (Shard(t, i), Shard(u, j)) =>
    i == j
    && (phys_equal(t, u) || Id.equal(t.id, u.id) && Tile.same_shape(t, u))
  | (Whole(_), Shard(_))
  | (Shard(_), Whole(_)) => false
  };

let rec tokens_eq = (a: list(token), b: list(token)): bool =>
  phys_equal(a, b)
  || (
    switch (a, b) {
    | ([], []) => true
    | ([x, ...xs], [y, ...ys]) => token_eq(x, y) && tokens_eq(xs, ys)
    | _ => false
    }
  );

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

let rec add_n_rows = (origin: Point.t, shape: Rows.shape, n, map: flat): flat =>
  switch (n) {
  | 0 => map
  | _ =>
    map
    |> add_n_rows(origin, shape, n - 1)
    |> add_row(origin.row + n - 1, shape)
  };

/* A real line break in a piece row keeps the source id. Only the end
   of the document has no such piece. Its marker keeps even an empty
   final line numbered, and never has a term or a measurement. */
let end_of_document =
  Piece.Secondary(
    Secondary.mk_newline(Id.derive(~salt="measured-end", Id.invalid)),
  );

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

// returns the measurement spanning the whole tile
let tile_span = (t: Tile.t, shards: Shards.t): measurement => {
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

let find_by_id_flat = (id: Id.t, map: flat): option(measurement) => {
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

/* Content bounds of the row currently being measured */
type row_content_ = {
  start_opt: option(int), /* column of first non-whitespace, None if none yet */
  end_col: int /* column after last non-whitespace */
};

type measure_acc = {
  seg: Segment.t, /* pieces accumulated on current row (reversed) */
  pos: Point.t,
  map: flat,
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

let of_tokens_inner =
    (
      ~final: bool,
      tokens: list(token),
      shape_map: Id.Map.t(ProjectorCore.Shape.t),
      refractor_rows: Id.Map.t(int),
    )
    : flat => {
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
      (shape: Rows.shape, origin: Point.t, map: flat, size: Point.t) => {
    let last = Point.add(origin, size);
    let map = add_n_rows(origin, shape, size.row, map);
    (mk_measurement(origin, last), map);
  };

  /* Measure a piece that stays on its row; records no row shapes */
  let calc_inline = (origin: Point.t, map: flat, size: Point.t) => {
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
      let num_rows = DeferredLinebreaks.of_secondary();
      let row_shape = shape_of_row_content_(acc.row_content, acc.pos.col);
      let size = Point.mk(~row=num_rows, ~col=0 - acc.pos.col);
      let (measure, map) =
        calc_with_shape(row_shape, acc.pos, acc.map, size);
      let map =
        add_piece_row(acc.pos.row, acc.seg @ [Piece.Secondary(w)], map);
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
          |> add_piece_row(acc.pos.row, acc.seg @ [end_of_document], _)
          |> add_n_empty_piece_rows(g - 1);
        }
        : acc.map;
    {
      ...acc,
      map,
    };
  };

  /* a refractor's deferred rows belong at the linebreak after its tile's
     last shard, not at any linebreak inside the tile */
  let defer_rows = (t: Tile.t) =>
    switch (Id.Map.find(refractor_rows, t.id)) {
    | Some(n) => DeferredLinebreaks.update(n)
    | None => ()
    };

  let rec go = (acc: measure_acc, seg: Segment.t): measure_acc =>
    List.fold_left(~f=of_piece, ~init=acc, seg)
  and of_piece = (acc: measure_acc, p: Piece.t): measure_acc =>
    switch (p) {
    | Secondary(w) => add_secondary(acc, w)
    | Grout(g) => add_grout(acc, g)
    | Projector(p) => add_projector(acc, p)
    | Tile(t) =>
      let acc =
        Aba.fold_left(
          add_shard(acc, t),
          (acc, seg) => add_shard(go(acc, seg), t),
          Aba.mk(t.shards, t.children),
        );
      defer_rows(t);
      acc;
    };
  let of_token = (acc: measure_acc, tok: token): measure_acc =>
    switch (tok) {
    | Whole(p) => of_piece(acc, p)
    | Shard(t, i) =>
      let acc = add_shard(acc, t, i);
      if (i == Tile.r_shard(t)) {
        defer_rows(t);
      };
      acc;
    };
  let initial_acc = {
    seg: [],
    pos: Point.zero,
    map: empty_flat,
    row_content: empty_row_content_,
  };
  let acc = List.fold_left(~f=of_token, ~init=initial_acc, tokens);
  add_top_level(~top_level=final, acc).map;
};

/* measured per chunk of whole lines (see Partition) and composed by row
   offsets; lookups translate chunk rows to absolute ones */

type chunk = {
  /* its item's anchor (ItemSpans), derived for a module's head and foot:
     the chunk's stable identity */
  c_anchor: Id.t,
  c_start: int, /* absolute starting row */
  c_height: int, /* cached flat_height: chunk_for_row runs per row_shape */
  c_tokens: list(token), /* the chunk's contents (for chunked views) */
  c_flat: flat,
};

type t = {
  chunks: array(chunk),
  /* piece id -> owning chunk's anchor (stable across repartitions,
     unlike indices); persistent, so old generations stay valid. A split
     tile maps to its foot, which applies its refractor rows */
  chunk_of_id: Lazy.t(Id.Map.t(Id.t)),
  /* a tile split between a module's head and foot -> (head, foot) */
  split: Id.Map.t((Id.t, Id.t)),
  /* anchor -> index in [chunks] (rebuilt O(#chunks) per generation) */
  anchor_index: IdTbl.t(int),
  total_rows: int,
};

let flat_height = (f: flat): int =>
  switch (Rows.max_binding_opt(f.rows)) {
  | Some((r, _)) => r + 1
  | None => 0
  };

let ids_of_flat = (f: flat): list(Id.t) =>
  List.map(~f=fst, Id.Map.to_alist(f.tiles))
  @ List.map(~f=fst, Id.Map.to_alist(f.grout))
  @ List.map(~f=fst, Id.Map.to_alist(f.secondary))
  @ List.map(~f=fst, Id.Map.to_alist(f.projectors));

let shift_point = (s: int, p: Point.t): Point.t => {
  ...p,
  row: p.row + s,
};
let shift_m = (s: int, m: measurement): measurement => {
  origin: shift_point(s, m.origin),
  last: shift_point(s, m.last),
};

/* [flats]: each chunk's anchor, tokens, measurement and height */
let mk_chunked =
    (~chunk_of_id, ~split, flats: list((Id.t, list(token), flat, int))): t => {
  let n = List.length(flats);
  let anchor_index = IdTbl.create(n > 0 ? n : 1);
  let (chunks_rev, total, _) =
    List.fold_left(
      ~f=
        ((acc, row, i), (anchor, tokens, f, h)) => {
          IdTbl.replace(anchor_index, anchor, i);
          (
            [
              {
                c_anchor: anchor,
                c_start: row,
                c_height: h,
                c_tokens: tokens,
                c_flat: f,
              },
              ...acc,
            ],
            row + h,
            i + 1,
          );
        },
      ~init=([], 0, 0),
      flats,
    );
  let chunks = Array.of_list(List.rev(chunks_rev));
  {
    chunks,
    chunk_of_id,
    split,
    anchor_index,
    total_rows: total,
  };
};

let chunk_of_anchor = (anchor: Id.t, m: t): option(chunk) =>
  switch (IdTbl.find_opt(m.anchor_index, anchor)) {
  | Some(i) => Some(m.chunks[i])
  | None => None
  };

let chunk_for_id = (id: Id.t, m: t): option(chunk) =>
  switch (Id.Map.find(Lazy.force(m.chunk_of_id), id)) {
  | None => None
  | Some(anchor) => chunk_of_anchor(anchor, m)
  };

let chunk_for_row = (row: int, m: t): option(chunk) => {
  let n = Array.length(m.chunks);
  let rec bs = (lo, hi) =>
    if (lo > hi) {
      None;
    } else {
      let mid = (lo + hi) / 2;
      let ch = m.chunks[mid];
      let h = ch.c_height;
      if (row < ch.c_start) {
        bs(lo, mid - 1);
      } else if (row >= ch.c_start + h && mid < n - 1) {
        bs(mid + 1, hi);
      } else {
        Some(ch);
      };
    };
  n == 0 ? None : bs(0, n - 1);
};

/* ---- public accessors (chunk-translated) ---- */

let shift_shards = (s: int, shards: Shards.t): Shards.t =>
  List.map(~f=((i, meas)) => (i, shift_m(s, meas)), shards);

/* [id]'s binding in one of its chunk's maps, in absolute rows */
let find_in =
    (
      ~chunk=?,
      field: flat => Id.Map.t('a),
      shift: (int, 'a) => 'b,
      id: Id.t,
      m: t,
    )
    : option('b) =>
  switch (
    switch (chunk) {
    | Some(_) => chunk
    | None => chunk_for_id(id, m)
    }
  ) {
  | Some(ch) =>
    Id.Map.find(field(ch.c_flat), id) |> Option.map(~f=shift(ch.c_start))
  | None => None
  };

let or_fail = (what: string, msg: string, found: option('a)): 'a =>
  switch (found) {
  | Some(x) => x
  | None => failwith(what ++ ": " ++ msg)
  };

/* a tile's shards; a split tile's from its head and its foot, whose
   shards all follow the head's */
let find_shards_by_id = (id: Id.t, m: t): option(Shards.t) =>
  switch (Id.Map.find(m.split, id)) {
  | Some((head, foot)) =>
    let part = anchor =>
      switch (chunk_of_anchor(anchor, m)) {
      | Some(ch) =>
        switch (Id.Map.find(ch.c_flat.tiles, id)) {
        | Some(shards) => shift_shards(ch.c_start, shards)
        | None => []
        }
      | None => []
      };
    switch (part(head) @ part(foot)) {
    | [] => None
    | shards => Some(shards)
    };
  | None => find_in(f => f.tiles, shift_shards, id, m)
  };
let find_shards = (~msg="", t: Tile.t, m: t): Shards.t =>
  or_fail("find_shards", msg, find_shards_by_id(t.id, m));
let find_w = (~chunk=?, ~msg="", w: Secondary.t, m: t): measurement =>
  or_fail(
    "find_w",
    msg,
    find_in(~chunk?, f => f.secondary, shift_m, w.id, m),
  );
let find_g = (~msg="", g: Grout.t, m: t): measurement =>
  or_fail("find_g", msg, find_in(f => f.grout, shift_m, g.id, m));
let find_pr_opt = (~chunk=?, p: Base.projector, m: t): option(measurement) =>
  find_in(~chunk?, f => f.projectors, shift_m, p.id, m);
let find_pr = (~chunk=?, ~msg="", p: Base.projector, m: t): measurement =>
  or_fail("find_pr", msg, find_pr_opt(~chunk?, p, m));
let find_p = (~msg="", p: Piece.t, m: t): measurement =>
  try(
    p
    |> Piece.get(
         w => find_w(w, m),
         g => find_g(g, m),
         t =>
           find_shards_by_id(t.id, m)
           |> Option.map(~f=tile_span(t))
           |> or_fail("find_t", msg),
         p => find_pr(p, m),
       )
  ) {
  | _ => failwith("find_p: " ++ msg ++ "id: " ++ Id.to_string(p |> Piece.id))
  };
let find_opt_by_id = (id: Id.t, m: t): option(measurement) =>
  switch (Id.Map.mem(m.split, id), chunk_for_id(id, m)) {
  | (true, _) =>
    find_shards_by_id(id, m)
    |> Option.map(~f=shards =>
         {
           origin: snd(List.hd_exn(shards)).origin,
           last: snd(List.last_exn(shards)).last,
         }
       )
  | (false, Some(ch)) =>
    find_by_id_flat(id, ch.c_flat) |> Option.map(~f=shift_m(ch.c_start))
  | (false, None) => None
  };

/* Projectors can share an id with their inner syntax. */
let is_laid_out = (p: Piece.t, m: t) =>
  switch (chunk_for_id(Piece.id(p), m)) {
  | None => false
  | Some(ch) =>
    let map = ch.c_flat;
    Piece.get(
      w => Id.Map.mem(map.secondary, w.id),
      g => Id.Map.mem(map.grout, g.id),
      t => Id.Map.mem(map.tiles, t.id) || Id.Map.mem(m.split, t.id),
      p => Id.Map.mem(map.projectors, p.id),
      p,
    );
  };
let find_by_id = (id: Id.t, m: t): option(measurement) => {
  let found = find_opt_by_id(id, m);
  if (Option.is_none(found)) {
    printf("Measured.WARNING: id %s not found", Id.to_string(id));
  };
  found;
};

let row_shape = (row: int, m: t): option(Rows.shape) =>
  switch (chunk_for_row(row, m)) {
  | Some(ch) => Rows.find_opt(row - ch.c_start, ch.c_flat.rows)
  | None => None
  };

/* the row's indentation: column of its first non-whitespace */
let row_indent = (row: int, m: t): int =>
  switch (row_shape(row, m)) {
  | Some(sh) => sh.content_start
  | None => 0
  };

let min_col_of_rows = (rs: list(row), m: t): col =>
  rs
  |> List.map(~f=r =>
       switch (row_shape(r, m)) {
       | Some(sh) => sh.content_start
       | None => Int.max_value
       }
     )
  |> List.fold_left(~f=min, ~init=Int.max_value);

let piece_rows = (m: t): list(list(Piece.t)) =>
  Array.fold(m.chunks, ~init=[], ~f=(acc, ch) => ch.c_flat.piece_rows @ acc);

/* The two halves of each split tile contribute a single tile. */
let tile_count = (m: t) =>
  Array.fold(m.chunks, ~init=0, ~f=(n, ch) =>
    n + Id.Map.length(ch.c_flat.tiles)
  )
  - Id.Map.length(m.split);

let total_rows = (m: t): int => m.total_rows;

let line_numbers = (map: t): list(option(int)) =>
  List.folding_map(List.rev(piece_rows(map)), ~init=1, ~f=(line, pieces) =>
    switch (pieces) {
    | [] => (line, None)
    | [_, ..._] => (line + 1, Some(line))
    }
  );

/* single-chunk measurement, without the incremental cache */
let of_segment_inner =
    (
      seg: Segment.t,
      shape_map: Id.Map.t(ProjectorCore.Shape.t),
      refractor_rows: Id.Map.t(int),
    )
    : t => {
  let tokens = List.map(~f=p => Whole(p), seg);
  let f = of_tokens_inner(~final=true, tokens, shape_map, refractor_rows);
  let anchor =
    switch (seg) {
    | [p, ..._] => Piece.id(p)
    | [] => Id.invalid
    };
  let chunk_of_id =
    lazy(
      List.fold_left(
        ~f=(acc, id) => Id.Map.set(acc, ~key=id, ~data=anchor),
        ~init=Id.Map.empty,
        ids_of_flat(f),
      )
    );
  mk_chunked(
    ~chunk_of_id,
    ~split=Id.Map.empty,
    [(anchor, tokens, f, flat_height(f))],
  );
};

/* Small, high-churn callers (sample values, projector snippets,
   CodeViewable, Printer): a bounded LRU keyed on all three arguments.
   Programs use the separate memo below. A probe-heavy
   program renders dozens of distinct values at once, so 16 entries would
   thrash every render. */
let small_cache_bound = 256;

let of_segment_memo =
  Core.Memo.general(
    ~hashable=Core.Hashtbl.Hashable.poly,
    ~cache_size_bound=small_cache_bound,
    ((seg, shape_map, refractor_rows)) =>
    of_segment_inner(seg, shape_map, refractor_rows)
  );

let of_segment =
    (
      seg: Segment.t,
      shape_map: Id.Map.t(ProjectorCore.Shape.t),
      refractor_rows: Id.Map.t(int),
    )
    : t =>
  of_segment_memo((seg, shape_map, refractor_rows));

/* Width in characters of row at measurement.origin */
let start_row_width = (measurement: measurement, measured: t): int =>
  switch (row_shape(measurement.origin.row, measured)) {
  | None => 0
  | Some(row) => row.max_col
  };

/* the layout's chunks: items' line slots (ItemSpans, Read), merged where
   items share a line, with the trivia
   between slots a chunk of its own. A module literal whose members start
   on their own lines splits into a head, its members' chunks and a foot;
   a member that is a let chain, into its items' chunks. A multiline
   collection or definition body can split at its own linebreaks. Every cut follows
   a linebreak: deferred linebreaks and the piece-row flush there, and
   nothing else carries across rows (indentation is plain whitespace), so a
   chunk measured alone matches the monolithic measurement */
module Partition = {
  module S = ItemSpans;

  type part = {
    p_anchor: Id.t,
    p_tokens: list(token),
    p_final: bool,
  };

  /* the chunks so far: the open one's tokens (reversed) and anchor once
     known, the closed ones, and the split tiles with (head, foot) */
  type builder = {
    mutable open_: list(token),
    mutable name: option(Id.t),
    mutable parts: list(part),
    mutable splits: list((Id.t, (Id.t, Id.t))),
  };

  /* a split item's head and foot anchors by its anchor: Id.derive
     hashes, and every partition names every split item */
  let names: Swept.t(Id.t, (Id.t, Id.t)) = Swept.mk();
  let names_of = (anchor: Id.t): (Id.t, Id.t) =>
    switch (Swept.find_opt(names, anchor)) {
    | Some(hf) => hf
    | None =>
      let hf = (
        Id.derive(~salt="head", anchor),
        Id.derive(~salt="foot", anchor),
      );
      Swept.replace(names, anchor, hf);
      hf;
    };

  let push = (b: builder, tok: token) => b.open_ = [tok, ...b.open_];
  /* A split tile contributes its delimiters alone. In particular a
     reused head must not keep an old copy of the module's members. */
  let push_shard = (b, t: Tile.t, i) =>
    push(
      b,
      Shard(
        {
          ...t,
          children: [],
        },
        i,
      ),
    );
  let push_range = (b: builder, arr: array(Piece.t), lo: int, hi: int) =>
    for (i in lo to hi - 1) {
      push(b, Whole(arr[i]));
    };
  /* a chunk is named by the first item starting in it, else by its first
     piece */
  let name = (b: builder, id: Id.t) =>
    if (Option.is_none(b.name)) {
      b.name = Some(id);
    };
  let close = (b: builder) =>
    switch (List.rev(b.open_)) {
    | [] => ()
    | [first, ..._] as toks =>
      let anchor = Option.value(b.name, ~default=token_id(first));
      b.parts = [
        {
          p_anchor: anchor,
          p_tokens: toks,

          p_final: false,
        },
        ...b.parts,
      ];
      b.open_ = [];
      b.name = None;
    };

  /* [lv]'s cut points in (a, b): its items' line slot edges that follow a
     linebreak, ascending. A slot can end at its level's end without one:
     a let chain's, before its member's `;` */
  let cuts = (lv: S.level, a: int, b: int): list(int) => {
    let ok = (x, acc) =>
      a < x
      && x < b
      && Piece.is_linebreak(lv.pieces[x - 1])
      && (
        switch (acc) {
        | [y, ..._] => y != x
        | [] => true
        }
      );
    Array.fold_right(
      lv.spans,
      ~f=
        (sp: S.span, acc) =>
          switch (sp.lines) {
          | Some((lo, hi)) =>
            let acc = ok(hi, acc) ? [hi, ...acc] : acc;
            ok(lo, acc) ? [lo, ...acc] : acc;
          | None => acc
          },
      ~init=[],
    );
  };

  /* From the item to its interior, each enclosing tile splits at
     its last child. Its earlier delimiters all stay on the head. */
  type frame = (int, Tile.t);
  type interior =
    | Members(S.level, int, int)
    | Lines(list((Tile.t, interior)));

  type split =
    | Body(list(frame), interior)
    | Chain(S.level)
    | RunLines(int, int, list((Tile.t, interior)));

  /* A complete list or case has one child containing its elements
     or rules. A local let chain is directly in the definition's last
     child. These need only the same line boundary as [cuts], without
     deciding whether an unfinished operand belongs to the next line. */
  let can_cut = (p: Piece.t) =>
    /* An incomplete tile may have shards on both sides of a cut.
       Code also tracks implicit constructors across whitespace. */
    switch (p) {
    | Tile(t) => Tile.is_complete(t) && !Id.is_implicit(t.id)
    | Secondary(_)
    | Grout(_)
    | Projector(_) => true
    };
  /* Plan only the tiles that actually straddle lines. A local let can
     put all its newlines in its last child, even several lets down.
     Decide from the inside out so we needn't rescan the same subtree
     for every enclosing let. */
  let rec lines = (seg: Segment.t) => {
    let inside = List.filter_map(seg, ~f=child);
    if ((!List.is_empty(inside) || List.exists(seg, ~f=Piece.is_linebreak))
        && List.for_all(seg, ~f=can_cut)) {
      Some(Lines(inside));
    } else {
      None;
    };
  }
  and child = (p: Piece.t) =>
    switch (p) {
    /* A bare in can end an operand without having a body to open. */
    | Tile({ children: [_, ..._], _ } as t)
        when Segment.is_in_tile(p) && Tile.is_complete(t) =>
      Option.map(lines(List.last_exn(t.children)), ~f=l => (t, l))
    | Tile(_)
    | Secondary(_)
    | Grout(_)
    | Projector(_) =>
      Option.bind(S.collection_child(p), ~f=((t, content)) =>
        Option.map(lines(content), ~f=l => (t, l))
      )
    };

  let written_lines = (lv: S.level, k) => {
    let (a, z) = lv.spans[k].core;
    let rec safe = i => i >= z || can_cut(lv.pieces[i]) && safe(i + 1);
    switch (S.site_of(lv, k)) {
    | Some(Kid(h, t)) =>
      Option.bind(lines(List.last_exn(t.children)), ~f=l =>
        safe(a) ? Some(Body([(h, t)], l)) : None
      )
    | Some(Run(_, lo, hi)) =>
      let rec plan = (i, newline, inside) =>
        if (i < lo) {
          (newline || !List.is_empty(inside)) && safe(a)
            ? Some(RunLines(lo, hi, inside)) : None;
        } else {
          let p = lv.pieces[i];
          let inside =
            switch (child(p)) {
            | Some(c) => [c, ...inside]
            | None => inside
            };
          plan(i - 1, newline || Piece.is_linebreak(p), inside);
        };
      plan(hi - 1, false, []);
    | None =>
      Option.bind(S.collection(lv, k), ~f=({ path, content }) =>
        Option.bind(lines(content), ~f=l =>
          safe(a) ? Some(Body(path, l)) : None
        )
      )
    };
  };

  /* where a module body's head ends and its foot starts: after the `{`
     line and at the `}` line, unless a member shares the line; then at
     the members' first or last cut */
  let edges = (ml: S.level): option((int, int)) => {
    let arr = ml.pieces;
    let len = Array.length(arr);
    let rec trivia = (i, z) =>
      i >= z || Piece.is_secondary(arr[i]) && trivia(i + 1, z);
    let rec fwd = i =>
      i < len && !Piece.is_linebreak(arr[i]) ? fwd(i + 1) : i;
    let rec back = i =>
      i >= 0 && !Piece.is_linebreak(arr[i]) ? back(i - 1) : i;
    let cs = cuts(ml, 0, len + 1);
    let (lb0, lbn) = (fwd(0), back(len - 1));
    let first = lb0 < len && trivia(0, lb0) ? Some(lb0 + 1) : List.hd(cs);
    let last =
      lbn >= 0 && trivia(lbn + 1, len) ? Some(lbn + 1) : List.last(cs);
    switch (first, last) {
    | (Some(f), Some(l)) when f < l => Some((f, l))
    | _ => None
    };
  };

  /* An opening or closing delimiter can share its line with those of
     other tiles. Record the actual chunk at each end, including when
     a nested split has already closed the line we started on. */
  let through_tile = (b, t: Tile.t, emit) => {
    let opens = Option.value_exn(b.name);
    let (earlier, last) = ListUtil.split_last(t.children);
    List.iteri(
      earlier,
      ~f=(j, kid) => {
        push_shard(b, t, j);
        List.iter(kid, ~f=p => push(b, Whole(p)));
      },
    );
    let j = List.length(earlier);
    push_shard(b, t, j);
    emit(last);
    push_shard(b, t, j + 1);
    b.splits = [(t.id, (opens, Option.value_exn(b.name))), ...b.splits];
  };

  let rec push_line = (b, inside, p: Piece.t) =>
    switch (inside, p) {
    | ([(t, Lines(kids)), ...rest], Tile(tile)) when phys_equal(t, tile) =>
      through_tile(b, t, seg =>
        ignore(List.fold(seg, ~init=kids, ~f=push_line(b)))
      );
      rest;
    | (_, Tile(_) | Secondary(_) | Grout(_) | Projector(_)) =>
      push(b, Whole(p));
      if (Piece.is_linebreak(p)) {
        close(b);
        /* Unlike the first piece on a line, its preceding newline
           can never be a shard of another line's tile. */
        b.name = Some(Piece.id(p));
      };
      inside;
    };
  /* [lv]'s pieces [a, z), cut at its cut points between; the caller
     closes at [z] */
  let rec level = (b: builder, lv: S.level, a: int, z: int) => {
    let n = Array.length(lv.spans);
    /* where item [k] starts: its first content (a core can open with a
       comment its slot leaves out) */
    let starts = k => {
      let (c0, c1) = lv.spans[k].core;
      let rec go = i =>
        i < c1 && Piece.is_secondary(lv.pieces[i]) ? go(i + 1) : i;
      go(c0);
    };
    let rec from = k => k < n && starts(k) < a ? from(k + 1) : k;
    /* the items starting before [x], from [k] */
    let rec upto = (k, x, acc) =>
      k < n && starts(k) < x
        ? upto(k + 1, x, [k, ...acc]) : (k, List.rev(acc));
    let rec regions = (r0, pts, k) =>
      switch (pts) {
      | [] => ()
      | [r1, ...pts] =>
        let (k', ks) = upto(k, r1, []);
        region(b, lv, r0, r1, ks);
        if (!List.is_empty(pts)) {
          close(b);
        };
        regions(r1, pts, k');
      };
    regions(a, cuts(lv, a, z) @ [z], from(0));
  }
  /* how item [k] splits, if its children start lines of their own */
  and split_of = (lv: S.level, k: int): option(split) =>
    switch (S.members(lv, k)) {
    | Some(members) =>
      switch (S.site_of(lv, k)) {
      | Some(site) =>
        switch (S.brace_of(lv.pieces, site)) {
        | Some((at, brace)) =>
          /* A member may share both brace lines, leaving no member
             slot to cut at. Its local definitions can still span lines. */
          let body =
            switch (edges(members)) {
            | Some((first, last)) => Some(Members(members, first, last))
            | None => lines(members.seg)
            };
          Option.map(body, ~f=body =>
            Body(
              switch (site) {
              | Run(_) => [(at, brace)]
              | Kid(h, t) => [(h, t), (at, brace)]
              },
              body,
            )
          );
        | None => None
        }
      | None => None
      }
    | None =>
      switch (S.chain(lv, k)) {
      | Some(cl) when cuts(cl, 0, Array.length(cl.pieces)) != [] =>
        Some(Chain(cl))
      | Some(_)
      | None => written_lines(lv, k)
      }
    }
  /* pieces [r0, r1) of [lv], holding items [ks]. The first can split even
     when another item shares the line of its closing delimiter */
  and region = (b: builder, lv: S.level, r0: int, r1: int, ks: list(int)) =>
    switch (ks) {
    | [k, ...rest] =>
      switch (split_of(lv, k)) {
      | Some(Body(path, body)) => split_item(b, lv, k, r0, r1, path, body)
      | Some(RunLines(lo, hi, inside)) =>
        name(b, lv.spans[k].anchor);
        push_range(b, lv.pieces, r0, lo);
        /* A comment at the end of the last member can belong to the
           closing brace's line, which the foot emits separately. */
        let rec emit = (i, rest) =>
          if (i < min(hi, r1)) {
            emit(i + 1, push_line(b, rest, lv.pieces[i]));
          };
        emit(lo, inside);
        push_range(b, lv.pieces, hi, r1);
      | Some(Chain(cl)) when List.is_empty(rest) =>
        /* the chain owns the trivia around it, which can start above
           [r0]: a blank line cuts there, and what is above it is in a
           chunk already */
        let (start, end_) = lv.spans[k].core;
        push_range(b, lv.pieces, r0, start);
        level(b, cl, max(0, r0 - start), min(r1, end_) - start);
        push_range(b, lv.pieces, end_, r1);
      | None
      | Some(Chain(_)) =>
        name(b, lv.spans[k].anchor);
        push_range(b, lv.pieces, r0, r1);
      }
    | [] => push_range(b, lv.pieces, r0, r1)
    }
  /* the item in its head, what is inside in chunks of its own, and its
     foot; the tiles on the way there are split between the two */
  and split_item = (b: builder, lv: S.level, k, r0, r1, path, body) => {
    let (head, foot) = names_of(lv.spans[k].anchor);
    b.name = Some(head);
    let emit = seg =>
      switch (body) {
      | Members(ml, first, last) =>
        push_range(b, ml.pieces, 0, first);
        close(b);
        level(b, ml, first, last);
        close(b);
        b.name = Some(foot);
        push_range(b, ml.pieces, last, Array.length(ml.pieces));
      | Lines(inside) =>
        ignore(List.fold(seg, ~init=inside, ~f=push_line(b)))
      };
    let rec through = (pieces, lo, hi, path: list(frame)) =>
      switch (path) {
      | [] => assert(false)
      | [(at, t), ...path] =>
        push_range(b, pieces, lo, at);
        through_tile(b, t, last =>
          switch (path) {
          | [] => emit(last)
          | [_, ..._] =>
            through(Array.of_list(last), 0, List.length(last), path)
          }
        );
        push_range(b, pieces, at + 1, hi);
      };
    through(lv.pieces, r0, r1, path);
  };

  /* the program's chunks in order, the last final; and its split tiles */
  let go =
      (~root: Sort.t, seg: Segment.t)
      : (list(part), list((Id.t, (Id.t, Id.t)))) =>
    switch (seg) {
    | [] => (
        [
          {
            p_anchor: Id.invalid,
            p_tokens: [],

            p_final: true,
          },
        ],
        [],
      )
    | _ =>
      let top = S.top(~ends=Read, ~root, seg);
      Swept.next_pass(names);
      let b = {
        open_: [],
        name: None,
        parts: [],
        splits: [],
      };
      level(b, top, 0, Array.length(top.pieces));
      close(b);
      let parts =
        switch (b.parts) {
        | [last, ...parts] => [
            {
              ...last,
              p_final: true,
            },
            ...parts,
          ]
        | [] => []
        };
      (List.rev(parts), b.splits);
    };
};

/* incremental chunked measurement, memoized per chunk anchor: an edit
   re-measures only chunks whose tokens or shape slices changed.
   IncrementalCheck.check_drawn compares the layout and lines to a
   whole measurement and draw. */
module Incr = {
  type entry = {
    e_tokens: list(token),
    e_final: bool,
    e_flat: flat,
    e_height: int,
    e_ids: list(Id.t),
    /* this chunk's shape/refractor bindings, descending by id (both
       writers cons over ascending iteration); a change re-measures it */
    mutable e_shape_slice: list((Id.t, ProjectorCore.Shape.t)),
    mutable e_refr_slice: list((Id.t, int)),
    /* the last build that used it */
    mutable e_gen: int,
  };

  /* The last build's id->anchor map and entries. Entries
     outside the current partition are dropped each build (old Measured.t
     values never consult the cache) */
  type cache = {
    mutable gen: int,
    mutable prev: option((Lazy.t(Id.Map.t(Id.t)), IdTbl.t(entry))),
    /* the last split tiles and their map */
    mutable split: (list((Id.t, (Id.t, Id.t))), Id.Map.t((Id.t, Id.t))),
  };
  let mk_cache = (): cache => {
    gen: 0,
    prev: None,
    split: ([], Id.Map.empty),
  };

  /* test hook: chunks re-measured, cumulative */
  let built = ref(0);

  /* bindings grouped by owning anchor under [map], descending by id */
  let slices_of =
      (map: Lazy.t(Id.Map.t(Id.t)), bindings: list((Id.t, 'a)))
      : IdTbl.t(list((Id.t, 'a))) => {
    let h = IdTbl.create(8);
    List.iter(
      ~f=
        ((id, v)) =>
          switch (Id.Map.find(Lazy.force(map), id)) {
          | Some(anchor) =>
            let cur =
              switch (IdTbl.find_opt(h, anchor)) {
              | Some(l) => l
              | None => []
              };
            IdTbl.replace(h, anchor, [(id, v), ...cur]);
          | None => ()
          },
      bindings,
    );
    h;
  };

  /* most chunks hold no projector or drawer */
  let slice_for = (h: IdTbl.t(list('a)), anchor: Id.t): list('a) =>
    IdTbl.length(h) == 0
      ? []
      : (
        switch (IdTbl.find_opt(h, anchor)) {
        | Some(l) => l
        | None => []
        }
      );

  let of_segment =
      (
        ~root: Sort.t,
        ~cache: cache,
        seg: Segment.t,
        shape_map: Id.Map.t(ProjectorCore.Shape.t),
        refractor_shape_map: Id.Map.t(int),
      )
      : t => {
    let (parts, splits) = Partition.go(~root, seg);
    let (prev_map, prev_entries) =
      switch (cache.prev) {
      | Some((m, e)) => (m, e)
      | None => (Lazy.from_val(Id.Map.empty), IdTbl.create(1))
      };
    cache.gen = cache.gen + 1;
    let gen = cache.gen;
    let shape_bindings = Id.Map.to_alist(shape_map);
    let refr_bindings = Id.Map.to_alist(refractor_shape_map);
    let shape_slices = slices_of(prev_map, shape_bindings);
    let refr_slices = slices_of(prev_map, refr_bindings);
    let new_entries = IdTbl.create(List.length(parts));
    let chunks =
      List.map(
        ~f=
          (
            { p_anchor: anchor, p_tokens: tokens, p_final: final }: Partition.part,
          ) => {
            let (e, carried) =
              switch (IdTbl.find_opt(prev_entries, anchor)) {
              | Some(e)
                  when
                    e.e_final == final
                    && tokens_eq(e.e_tokens, tokens)
                    && e.e_shape_slice == slice_for(shape_slices, anchor)
                    && e.e_refr_slice == slice_for(refr_slices, anchor) => (
                  e,
                  true,
                )
              | _ =>
                incr(built);
                let f =
                  of_tokens_inner(
                    ~final,
                    tokens,
                    shape_map,
                    refractor_shape_map,
                  );
                (
                  {
                    e_tokens: tokens,
                    e_final: final,
                    e_flat: f,
                    e_height: flat_height(f),
                    e_ids: ids_of_flat(f),
                    e_shape_slice: [], /* filled below from the new map */
                    e_refr_slice: [],
                    e_gen: gen,
                  },
                  false,
                );
              };
            e.e_gen = gen;
            IdTbl.replace(new_entries, anchor, e);
            (anchor, e.e_tokens, e, carried);
          },
        parts,
      );
    /* A draw by row already knows the chunk. Until a lookup by id,
       there is no reverse index to maintain. A deferred build reads
       only this snapshot's immutable ids and splits, never a predecessor
       thunk or a later generation's cache. Once built, patch it eagerly:
       the diff reads e_gen while it still names this generation. */
    let prev_map =
      Lazy.is_val(prev_map) ? Lazy.force(prev_map) : Id.Map.empty;
    let index = () => {
      /* diff the previous chunk_of_id: drop the ids of the entries this
         build didn't reach (vanished or rebuilt chunks), then add the
         rebuilt ones' ids (O(changed), no dead ids). A chunk rebuilt under
         its old anchor keeps most of its ids, which stay put */
      let map = ref(prev_map);
      /* A cold read has no ids to remove or preserve. Build the reverse
         index directly, without a second copy in the change table. */
      if (Id.Map.is_empty(prev_map)) {
        List.iter(chunks, ~f=((anchor, _, e: entry, _)) =>
          List.iter(e.e_ids, ~f=id =>
            map := Id.Map.set(map^, ~key=id, ~data=anchor)
          )
        );
      } else {
        let rebuilt = IdTbl.create(64);
        List.iter(
          ~f=
            ((anchor, _, e: entry, carried)) =>
              if (!carried) {
                List.iter(
                  ~f=id => IdTbl.replace(rebuilt, id, anchor),
                  e.e_ids,
                );
              },
          chunks,
        );
        IdTbl.iter(
          (anchor, old_e: entry) =>
            if (old_e.e_gen != gen) {
              List.iter(
                ~f=
                  id =>
                    switch (IdTbl.find_opt(rebuilt, id)) {
                    | Some(a) when phys_equal(a, anchor) => ()
                    | _ => map := Id.Map.remove(map^, id)
                    },
                old_e.e_ids,
              );
            },
          prev_entries,
        );
        IdTbl.iter(
          (id, anchor) =>
            switch (Id.Map.find(map^, id)) {
            | Some(a) when phys_equal(a, anchor) => ()
            | _ => map := Id.Map.set(map^, ~key=id, ~data=anchor)
            },
          rebuilt,
        );
      };
      /* a split tile is in two chunks: it maps to its foot */
      List.iter(
        ~f=
          ((id, (_, foot))) =>
            switch (Id.Map.find(map^, id)) {
            | Some(a) when phys_equal(a, foot) => ()
            | _ => map := Id.Map.set(map^, ~key=id, ~data=foot)
            },
        splits,
      );
      map^;
    };
    let chunk_of_id =
      Id.Map.is_empty(prev_map) ? lazy(index()) : Lazy.from_val(index());
    let shape_slices = slices_of(chunk_of_id, shape_bindings);
    let refr_slices = slices_of(chunk_of_id, refr_bindings);
    List.iter(
      ~f=
        ((anchor, _, e: entry, _)) => {
          e.e_shape_slice = slice_for(shape_slices, anchor);
          e.e_refr_slice = slice_for(refr_slices, anchor);
        },
      chunks,
    );
    cache.prev = Some((chunk_of_id, new_entries));
    /* the same splits hold the same ids */
    let rec same = (a, b) =>
      switch (a, b) {
      | ([], []) => true
      | ([(i, hf), ...a], [(j, hf'), ...b]) =>
        phys_equal(i, j)
        && phys_equal(fst(hf), fst(hf'))
        && phys_equal(snd(hf), snd(hf'))
        && same(a, b)
      | _ => false
      };
    if (!same(fst(cache.split), splits)) {
      cache.split = (splits, Id.Map.of_list(splits));
    };
    mk_chunked(
      ~chunk_of_id,
      ~split=snd(cache.split),
      List.map(
        ~f=((a, tokens, e: entry, _)) => (a, tokens, e.e_flat, e.e_height),
        chunks,
      ),
    );
  };
};

/* A measurement survives small snippet churn as before. Only this
   bounded table holds the working chunk memo. A snapshot
   of the editor keeps its own measured rows, never that working state. */
let program_cache_bound = ProgramMemo.small_bound;

let program = {
  let memo =
    ProgramMemo.incremental(
      ~is_large=((_, (seg, _, _)), _) => ProgramMemo.is_large(seg),
      (prior, (root, (seg, shapes, rows))) => {
        let cache =
          switch (prior) {
          | Some((_, cache)) => cache
          | None => Incr.mk_cache()
          };
        (Incr.of_segment(~root, ~cache, seg, shapes, rows), cache);
      },
    );
  (~root, ~previous=?, seg, shape_map, refractor_rows) => {
    let root = Segment.root_sort(root);
    let previous = Option.map(previous, ~f=key => (root, key));
    fst(memo(~previous?, (root, (seg, shape_map, refractor_rows))));
  };
};

let of_program_segment = (~root, seg, shapes, rows) =>
  program(~root, seg, shapes, rows);
