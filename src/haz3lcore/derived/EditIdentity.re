/* Structural replacements own only their selected region. Reuse unchanged
   pieces there; never search the whole program for equal-looking syntax.
   A changed construct gets the parser's id, while unchanged descendants,
   prefixes and suffixes retain their existing ids and objects. */
let rec same_content = (a: Segment.t, b: Segment.t): bool =>
  phys_equal(a, b)
  || List.length(a) == List.length(b)
  && List.for_all2_exn(a, b, ~f=same_piece)
and same_piece = (a: Piece.t, b: Piece.t): bool =>
  phys_equal(a, b)
  || (
    switch (a, b) {
    | (Tile(a), Tile(b)) =>
      same_shape(a, b) && same_content_children(a.children, b.children)
    | (Secondary(a), Secondary(b)) => Poly.equal(a.content, b.content)
    | (Grout(a), Grout(b)) => Grout.equal_shape(a.shape, b.shape)
    /* Projectors own state beyond their printed syntax. Do not transplant
       a new instance onto an old one merely because they print alike. */
    | (Projector(_), Projector(_)) =>
      Id.equal(Piece.id(a), Piece.id(b)) && Piece.equal(a, b)
    /* every kind is named, so a new kind of piece fails to compile here
       until it is given its own rule above */
    | (Tile(_) | Secondary(_) | Grout(_) | Projector(_), _) => false
    }
  )
and same_content_children = (a, b) =>
  List.length(a) == List.length(b)
  && List.for_all2_exn(a, b, ~f=same_content)
and same_shape = (a: Tile.t, b: Tile.t): bool =>
  Poly.equal(a.form, b.form)
  && Sort.equal(a.sort, b.sort)
  && List.equal(Int.equal, a.shards, b.shards);

let rec reuse = (old: Segment.t, fresh: Segment.t): Segment.t =>
  if (same_content(old, fresh)) {
    old;
  } else {
    let rec prefix = (old, fresh, acc) =>
      switch (old, fresh) {
      | ([a, ...aa], [b, ...bb]) when same_piece(a, b) =>
        prefix(aa, bb, [a, ...acc])
      | _ => (List.rev(acc), old, fresh)
      };
    let (pre, old, fresh) = prefix(old, fresh, []);
    let (suf, old, fresh) = prefix(List.rev(old), List.rev(fresh), []);
    let (old, fresh) = (List.rev(old), List.rev(fresh));
    let middle =
      List.length(old) == List.length(fresh)
        ? List.map2_exn(old, fresh, ~f=reuse_piece) : fresh;
    pre @ middle @ List.rev(suf);
  }
and reuse_piece = (old: Piece.t, fresh: Piece.t): Piece.t =>
  if (same_piece(old, fresh)) {
    old;
  } else {
    switch (old, fresh) {
    | (Tile(a), Tile(b))
        when
          same_shape(a, b)
          && List.length(a.children) == List.length(b.children) =>
      Tile({
        ...b,
        children: List.map2_exn(a.children, b.children, ~f=reuse),
      })
    /* named for the same reason as in same_piece: a new kind of piece
       must say here whether its children can be reused */
    | (Tile(_) | Secondary(_) | Grout(_) | Projector(_), _) => fresh
    };
  };

/* Recover sharing after a structural operation that kept ids but rebuilt
   records. Strict comparison includes ids (unlike derived Piece.equal). */
let collect = (~init, ~put, seg: Segment.t) => {
  let rec add = (acc, ps) =>
    List.fold(
      ps,
      ~init=acc,
      ~f=(acc, p: Piece.t) => {
        let acc = put(acc, ~key=Piece.id(p), ~data=p);
        switch (p) {
        | Tile(t) => List.fold(t.children, ~init=acc, ~f=add)
        | Grout(_)
        | Projector(_)
        | Secondary(_) => acc
        };
      },
    );
  add(init, seg);
};

let index = collect(~init=Id.Map.empty, ~put=Id.Map.set);

/* Restore looks up each input piece once. Building a persistent map for
   this one pass costs a path of allocations per piece on every key. */
let originals = seg =>
  collect(
    ~init=Hashtbl.create((module Id.Key)),
    ~put=
      (table, ~key, ~data) => {
        Hashtbl.set(table, ~key, ~data);
        table;
      },
    seg,
  );

let restore = (before: Segment.t, after: Segment.t): Segment.t => {
  let originals = originals(before);
  let rec seg = ps => Util.ListUtil.map_keep(piece, ps)
  and piece = p =>
    switch (Hashtbl.find(originals, Piece.id(p))) {
    | Some(old) when phys_equal(old, p) || Poly.compare(old, p) == 0 => old
    | _ =>
      switch (p) {
      | Tile(t) =>
        let t' = Tile.map_children(seg, t);
        phys_equal(t', t) ? p : Tile(t');
      | Grout(_)
      | Projector(_)
      | Secondary(_) => p
      }
    };
  let next = seg(after);
  Segment.ptr_eq(before, next) ? before : next;
};
