/* Lanes for stacked probe underlines, and the rows a tall stack reserves below its line. */

open Util;
open Poly;

type underline = {
  row: int,
  left: int,
  right: int,
};

type span = (float, float);

type drawn = {
  lane: int,
  mark: float,
  gap: span,
};

type t = Id.Map.t(drawn);

let mark_cols = 1.15;

let free_lanes = 2;

let step = 4.;

let min_col = (~first: Point.t, ~last: Point.t, ~rows: Measured.Rows.t): int =>
  min(
    first.col,
    Measured.Rows.min_content_start(
      List.range(first.row, last.row + 1),
      rows,
    ),
  );

let underline_of =
    (~rows: Measured.Rows.t, (first, last): (Point.t, Point.t)): underline => {
  row: last.row,
  left: first.row == last.row ? first.col : min_col(~first, ~last, ~rows),
  right: last.col,
};

let meet = (a: underline, b: underline): bool =>
  a.row == b.row && a.left < b.right && b.left < a.right;

let place =
    (~row_lines: list(underline)=[], us: list((Id.t, underline)))
    : list((Id.t, underline, int)) =>
  List.fold(
    us,
    ~init=[],
    ~f=(placed, (id, u)) => {
      let taken =
        List.filter_map(placed, ~f=((_, other, lane)) =>
          meet(u, other) ? Some(lane) : None
        );
      let taken =
        List.exists(row_lines, ~f=meet(u)) ? [0, ...taken] : taken;
      let rec free = lane =>
        List.mem(taken, lane, ~equal=Int.equal) ? free(lane + 1) : lane;
      placed @ [(id, u, free(0))];
    },
  );

let join_rows = (us: list(underline)): list(underline) =>
  List.fold(us, ~init=[], ~f=(joined, u) =>
    switch (List.partition_tf(joined, ~f=j => j.row == u.row)) {
    | ([j, ..._], rest) => [
        {
          row: u.row,
          left: min(j.left, u.left),
          right: max(j.right, u.right),
        },
        ...rest,
      ]
    | ([], rest) => [u, ...rest]
    }
  );

let shard_lines =
    (id: Id.t, term_data: TermData.t, measured: Measured.t): list(underline) =>
  switch (TermData.root_piece(id, term_data)) {
  | Some(Tile(t)) =>
    Measured.find_shards(~msg="UnderlineLanes.shard_lines", t, measured)
    |> List.map(~f=((_, m: Measured.measurement)) =>
         {
           row: m.last.row,
           left: m.origin.col,
           right: m.last.col,
         }
       )
    |> join_rows
  | Some(_)
  | None => []
  };

let row_lines_of =
    (ids: list(Id.t), term_data: TermData.t, measured: Measured.t)
    : list(underline) =>
  List.concat_map(ids, ~f=id =>
    switch (TermData.extreme_measures(id, term_data, measured)) {
    | Some(range) => [
        underline_of(~rows=measured.rows, range),
        ...shard_lines(id, term_data, measured),
      ]
    | None => []
    }
  );

let placed =
    (
      ~marked: list(Id.t),
      manuals: Refractors.RefractorList.t,
      term_data: TermData.t,
      measured: Measured.t,
    )
    : list((Id.t, underline, int)) =>
  manuals
  |> List.rev
  |> List.filter_map(~f=((id, _)) =>
       TermData.extreme_measures(id, term_data, measured)
       |> Option.map(~f=range =>
            (id, underline_of(~rows=measured.rows, range))
          )
     )
  |> place(~row_lines=row_lines_of(marked, term_data, measured));

let around = (mark: float, count: int): span => {
  let half = mark_cols *. float_of_int(count) /. 2.;
  (mark -. half, mark +. half);
};

let overlap = ((a, b): span, (c, d): span): bool => a < d && c < b;

let middle = (u: underline): float => float_of_int(u.left + u.right) /. 2.;

let mark_at = (taken: list(span), u: underline, count: int): float => {
  let (left, right) = (float_of_int(u.left), float_of_int(u.right));
  let fits = mark => {
    let (a, b) as span = around(mark, count);
    a >= left && b <= right && !List.exists(taken, ~f=overlap(span));
  };
  let steps = 2 * (u.right - u.left);
  List.init(
    steps,
    ~f=i => {
      let shift = 0.5 *. float_of_int((i + 1) / 2);
      middle(u) +. (i mod 2 == 1 ? shift : -. shift);
    },
  )
  |> List.find(~f=fits)
  |> Option.value(~default=middle(u));
};

let near =
    ((u, lane): (underline, int), (u', lane'): (underline, int)): bool =>
  u.row == u'.row && abs(lane - lane') <= 1;

let lanes = (~count: Id.t => int, placed: list((Id.t, underline, int))): t => {
  let marked =
    List.fold(
      placed,
      ~init=[],
      ~f=(marked, (id, u, lane)) => {
        let taken =
          List.filter_map(marked, ~f=((_, u', lane', _, span)) =>
            near((u, lane), (u', lane')) ? Some(span) : None
          );
        let mark = mark_at(taken, u, count(id));
        marked @ [(id, u, lane, mark, around(mark, count(id)))];
      },
    );
  List.fold(marked, ~init=Id.Map.empty, ~f=(acc, (id, _, lane, mark, gap)) =>
    Id.Map.set(
      acc,
      ~key=id,
      ~data={
        lane,
        mark,
        gap,
      },
    )
  );
};

let alone = (u: underline, count: int): drawn => {
  let mark = middle(u);
  {
    lane: 0,
    mark,
    gap: around(mark, count),
  };
};

let solid = (u: underline, (a, b): span): list(span) =>
  [(float_of_int(u.left), a), (b, float_of_int(u.right))]
  |> List.filter(~f=((from, upto)) => from < upto);

let reserve =
    (drawers: Id.Map.t(int), placed: list((Id.t, underline, int)))
    : Id.Map.t(int) =>
  List.fold(
    placed,
    ~init=drawers,
    ~f=(acc, (id, u, lane)) => {
      let on_row = List.filter(placed, ~f=((_, o, _)) => o.row == u.row);
      let tallest = List.for_all(on_row, ~f=((_, _, l)) => l <= lane);
      let first_tallest =
        switch (List.find(on_row, ~f=((_, _, l)) => l == lane)) {
        | Some((first, _, _)) => Id.equal(first, id)
        | None => false
        };
      let drawer_open =
        List.exists(on_row, ~f=((o, _, _)) => Id.Map.mem(drawers, o));
      lane >= free_lanes && tallest && first_tallest && !drawer_open
        ? Id.Map.set(acc, ~key=id, ~data=1) : acc;
    },
  );

type short_row = {
  id: Id.t,
  row: int,
  height: float,
};

let last_row =
    (id: Id.t, term_data: TermData.t, measured: Measured.t): option(int) =>
  switch (TermData.root_piece(id, term_data)) {
  | Some(Tile(t)) =>
    Measured.find_shards(~msg="UnderlineLanes.last_row", t, measured)
    |> List.last
    |> Option.map(~f=((_, m: Measured.measurement)) => m.last.row)
  | root =>
    Measured.find_by_id(
      Option.value_map(root, ~default=id, ~f=Piece.id),
      measured,
    )
    |> Option.map(~f=(m: Measured.measurement) => m.last.row)
  };

let short_rows =
    (
      ~drawers: Id.Map.t(int),
      ~rows: Id.Map.t(int),
      placed: list((Id.t, underline, int)),
      term_data: TermData.t,
      measured: Measured.t,
    )
    : list(short_row) => {
  let piece_rows = Array.of_list_rev(measured.piece_rows);
  let blank = row =>
    row < Array.length(piece_rows) && List.is_empty(piece_rows[row]);
  placed
  |> List.filter_map(~f=((id, _, lane)) =>
       Id.Map.mem(rows, id) && !Id.Map.mem(drawers, id)
         ? last_row(id, term_data, measured)
           |> Option.map(~f=row => row + 1)
           |> Option.filter(~f=blank)
           |> Option.map(~f=row =>
                {
                  id,
                  row,
                  height: step *. float_of_int(lane - free_lanes + 1),
                }
              )
         : None
     )
  |> List.sort(~compare=(a, b) => Int.compare(a.row, b.row));
};
