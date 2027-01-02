open Haz3lcore;

/* Count the visible pieces independently of layout. A projector occupies
   one place. Its enclosed syntax is not part of this drawing. */
type kind =
  | Shard(int)
  | Grout
  | Secondary
  | Projector;

let rec pieces = (seg, acc) =>
  List.fold(seg, ~init=acc, ~f=(acc, p: Piece.t) =>
    switch (p) {
    | Tile(t) =>
      let here =
        List.fold(t.shards, ~init=acc, ~f=(a, i) =>
          [(t.id, Shard(i)), ...a]
        );
      List.fold(t.children, ~init=here, ~f=(a, child) => pieces(child, a));
    | Grout(g) => [(g.id, Grout), ...acc]
    | Secondary(w) => [(w.id, Secondary), ...acc]
    | Projector(p) => [(p.id, Projector), ...acc]
    }
  );

let entries = (m: Measured.t) => {
  let singles = (map, kind) =>
    Id.Map.keys(map) |> List.map(~f=id => (id, kind));
  List.concat_map(Id.Map.to_alist(m.tiles), ~f=((id, shards)) =>
    List.map(shards, ~f=((i, _)) => (id, Shard(i)))
  )
  @ singles(m.grout, Grout)
  @ singles(m.secondary, Secondary)
  @ singles(m.projectors, Projector);
};

let rec distinct = keys =>
  switch (keys) {
  | [(id, k), ...[(other, l), ..._] as rest] =>
    (
      !Id.equal(id, other)
      || (
        switch (k, l) {
        | (Shard(i), Shard(j)) => i != j
        /* Only distinct shards of one tile can share a visible ID. */
        | _ => false
        }
      )
    )
    && distinct(rest)
  | [_]
  | [] => true
  };

/* Every visible piece has exactly one measurement and every measurement belongs to one piece. */
let measured_once = (~measured=?, segment) => {
  let sorted = List.sort(~compare=Poly.compare);
  let expected = sorted(pieces(segment, []));
  let actual = () =>
    Option.value_or_thunk(measured, ~default=() =>
      Measured.of_segment(segment, Id.Map.empty, Id.Map.empty)
    )
    |> entries
    |> sorted;
  distinct(expected) && Poly.equal(expected, actual());
};

let check = (~measured=?, segment) =>
  if (!measured_once(~measured?, segment)) {
    failwith("measured_once: " ++ Printer.of_segment(~holes="?", segment));
  };
