open Util;
open OptUtil.Syntax;

[@deriving (show({ with_path: false }), sexp, yojson)]
type data = {
  skel: Skel.t,
  sort: Sort.t,
  base_seg: Segment.t,
  code: Segment.t,
  root_piece: Piece.t,
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type t = Id.Map.t(data);

let empty: t = Id.Map.empty;

let mk = (p: Piece.t, sort: Sort.t, skel: Skel.t, base_seg: Segment.t): data => {
  skel,
  sort,
  base_seg,
  code: base_seg,
  root_piece: p,
};

/* Root piece of a term by id — works for tiles, grouts, secondaries, and
   projectors. Useful for editor-membership checks where any piece type is
   acceptable (e.g. jumping to a hole by its grout id). */
let root_piece = (id: Id.t, data: t): option(Piece.t) =>
  Option.map(~f=d => d.root_piece, Id.Map.find(data, id));

let root_tile = (id: Id.t, data: t): option(Tile.t) =>
  switch (root_piece(id, data)) {
  | Some(Tile(t)) => Some(t)
  | _ => None
  };

let sort = (id: Id.t, data: t): Sort.t =>
  switch (Id.Map.find(data, id)) {
  | Some({ sort, _ }) => sort
  | None => Any
  };

let extremes_opt = (id: Id.t, data: t) =>
  /* This currently fails for singleton labelled tuples due
     to their maketerm hack, otherwise the extreme functions
     could be failwiths instead of options */
  switch (Id.Map.find(data, id)) {
  | Some({ skel, base_seg, _ }) =>
    let (l, r) = Skel.range(skel);
    switch (List.nth_exn(base_seg, l), List.nth_exn(base_seg, r)) {
    | exception _ => None
    | (l, r) => Some((l, r))
    };
  | None => None
  };

let extremes_shards = (id: Id.t, data: t): option((Piece.t, Piece.t)) =>
  extremes_opt(id, data)
  |> Option.map(~f=((l, r)) => (Piece.l_shard_of(l), Piece.r_shard_of(r)));

let extreme_ids = (id: Id.t, data: t): option((Id.t, Id.t)) =>
  extremes_opt(id, data)
  |> Option.map(~f=((l, r)) => (Piece.id(l), Piece.id(r)));

let extreme_measures = (id: Id.t, data: t, measured: Measured.t) =>
  switch (extremes_opt(id, data)) {
  | Some((l, r))
      when
        !Measured.is_laid_out(l, measured)
        || !Measured.is_laid_out(r, measured) =>
    None
  | Some((l, r)) =>
    switch (
      Measured.find_p(l, measured).origin,
      Measured.find_p(r, measured).last,
    ) {
    | exception _ => None
    | (l, r) => Some((l, r))
    }
  | None => None
  };

let within = (skel: Skel.t, seg: Segment.t): option(Segment.t) => {
  let (l, r) = Skel.range(skel);
  l >= 0 && l <= r && r < List.length(seg)
    ? Some(ListUtil.sublist((l, r + 1), seg)) : None;
};

/* The segment corresponding to the `id` term */
let segment = (id: Id.t, data: t): option(Segment.t) => {
  let* { base_seg, skel, _ } = Id.Map.find(data, id);
  let+ seg = within(skel, base_seg);
  List.remove_consecutive_duplicates(seg, ~equal=(a, b) =>
    Id.equal(Piece.id(a), Piece.id(b))
  );
};

let code = (id: Id.t, data: t): option(Segment.t) => {
  let* { code, skel, _ } = Id.Map.find(data, id);
  within(skel, code);
};

let get_term_rows =
    (id: Id.t, data: t, measured: Measured.t)
    : option((int, list(Segment.t))) => {
  let+ (start, final) = extreme_measures(id, data, measured);
  let term_rows =
    measured.piece_rows
    |> List.rev
    |> Util.ListUtil.sublist((start.row, final.row + 1))
    |> List.map(~f=List.rev);
  (start.row, term_rows);
};

let get_root_id_using_ranges =
    (s: Base.segment, data: t, measured: Measured.t): option(Id.t) => {
  let id_and_ranges =
    s
    |> List.filter_map(~f=(p: Piece.t) => {
         let id = Piece.id(p);
         let range_opt = extreme_measures(id, data, measured);
         Option.map(~f=r => (id, r), range_opt);
       });
  ListUtil.max(
    ((_, (start1, end1)), (_, (start2, end2))) =>
      switch (Point.comp(start1, start2)) {
      | Under => Direction.Left
      | Over => Direction.Right
      | Exact =>
        switch (Point.comp(end1, end2)) {
        | Under => Direction.Right
        | Over => Direction.Left
        | Exact => Direction.Right
        }
      },
    id_and_ranges,
  )
  |> Option.map(~f=fst);
};
