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
      Tile.same_shape(a, b) && same_content_children(a.children, b.children)
    | (Secondary(a), Secondary(b)) => Poly.equal(a.content, b.content)
    | (Grout(a), Grout(b)) => Grout.equal(a, b)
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
  && List.for_all2_exn(a, b, ~f=same_content);

/* Structural editing matches the text it just parsed against old pieces
   to recover their ids. Replaying its result must match the ids too. */
let split_change = (~equal, old, fresh) => {
  let rec prefix = (old, fresh, acc) =>
    switch (old, fresh) {
    | ([a, ...aa], [b, ...bb]) when equal(a, b) =>
      prefix(aa, bb, [a, ...acc])
    /* Stop at a difference or the end of either segment. */
    | _ => (List.rev(acc), old, fresh)
    };
  let (pre, old, fresh) = prefix(old, fresh, []);
  let (suf, old, fresh) = prefix(List.rev(old), List.rev(fresh), []);
  (pre, List.rev(old), List.rev(fresh), List.rev(suf));
};

let rec reuse = (old: Segment.t, fresh: Segment.t): Segment.t =>
  if (same_content(old, fresh)) {
    old;
  } else {
    let (pre, old, fresh, suf) = split_change(~equal=same_piece, old, fresh);
    let middle =
      List.length(old) == List.length(fresh)
        ? List.map2_exn(old, fresh, ~f=reuse_piece) : fresh;
    pre @ middle @ suf;
  }
and reuse_piece = (old: Piece.t, fresh: Piece.t): Piece.t =>
  if (same_piece(old, fresh)) {
    old;
  } else {
    switch (old, fresh) {
    | (Tile(a), Tile(b))
        when
          Tile.same_shape(a, b)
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
let index = (seg: Segment.t): Id.Map.t(Piece.t) => {
  let rec add = (acc, ps) =>
    List.fold(
      ps,
      ~init=acc,
      ~f=(acc, p: Piece.t) => {
        let acc = Id.Map.set(acc, ~key=Piece.id(p), ~data=p);
        switch (p) {
        | Tile(t) => List.fold(t.children, ~init=acc, ~f=add)
        | Grout(_)
        | Projector(_)
        | Secondary(_) => acc
        };
      },
    );
  add(Id.Map.empty, seg);
};

let restore =
    (~keep_children=_ => false, before: Segment.t, after: Segment.t)
    : Segment.t => {
  let originals = index(before);
  let rec seg = ps => Util.ListUtil.map_keep(piece, ps)
  and piece = p =>
    switch (Id.Map.find(originals, Piece.id(p))) {
    | Some(Tile(a) as old)
        when
          keep_children(a)
          && (
            switch (p) {
            | Tile(b) => Tile.same_shape(a, b)
            | Grout(_)
            | Projector(_)
            | Secondary(_) => false
            }
          ) => old
    | Some(old) when Piece.identical(old, p) => old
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

/* Each skip counts unchanged pieces after the preceding change. Shards
   can share an id, so positions on the wire always count pieces. */
[@deriving sexp]
type edit = list(change)
and change =
  | Replace(int, int, Segment.t)
  | Inside(int, list(edit));

let key = (p: Piece.t) => (
  Piece.id(p),
  switch (p) {
  | Tile(t) => t.shards
  | Grout(_)
  | Projector(_)
  | Secondary(_) => []
  },
);

let rec between = (~before: Segment.t, ~after: Segment.t): edit =>
  if (Segment.ptr_eq(before, after)) {
    [];
  } else {
    let (prefix, old, fresh, _) =
      split_change(~equal=Piece.identical, before, after);
    /* Match surviving pieces in order even when insertions or deletions
       shifted them. Only the untrimmed middle needs an index. A move
       behind the read position is sent as fresh syntax. */
    let length = List.length(old);
    let positions = Stdlib.Hashtbl.create(length);
    List.iteri(old, ~f=(i, p) =>
      Stdlib.Hashtbl.replace(positions, key(p), (i, p))
    );
    let flush = (changes, skip, count, added) =>
      count == 0 && List.is_empty(added)
        ? (changes, skip)
        : ([Replace(skip, count, List.rev(added)), ...changes], 0);
    let rec scan = (changes, skip, pos, added, pieces) =>
      switch (pieces) {
      | [] => List.rev(fst(flush(changes, skip, length - pos, added)))
      | [p, ...ps] =>
        switch (Stdlib.Hashtbl.find_opt(positions, key(p))) {
        | Some((i, q)) when i >= pos && Piece.identical(p, q) =>
          let (changes, skip) = flush(changes, skip, i - pos, added);
          scan(changes, skip + 1, i + 1, [], ps);
        | Some((i, Tile(a))) when i >= pos =>
          switch (p) {
          | Tile(b)
              when
                Tile.same_shape(a, b)
                && List.length(a.children) == List.length(b.children) =>
            let (changes, skip) = flush(changes, skip, i - pos, added);
            let children =
              List.map2_exn(a.children, b.children, ~f=(before, after) =>
                between(~before, ~after)
              );
            scan([Inside(skip, children), ...changes], 0, i + 1, [], ps);
          | Tile(_)
          | Secondary(_)
          | Grout(_)
          | Projector(_) => scan(changes, skip, pos, [p, ...added], ps)
          }
        /* Only a surviving tile can be patched from within. */
        | None
        | Some((_, Tile(_) | Secondary(_) | Grout(_) | Projector(_))) =>
          scan(changes, skip, pos, [p, ...added], ps)
        }
      };
    scan([], List.length(prefix), 0, [], fresh);
  };

let rec apply = (edit, before: Segment.t): Segment.t => {
  let rec loop = (rev, rest, changes) =>
    switch (changes) {
    | [] => List.rev_append(rev, rest)
    | [change, ...tail] =>
      let skip =
        switch (change) {
        | Replace(n, _, _)
        | Inside(n, _) => n
        };
      let (prefix, rest) = Util.ListUtil.split_n(skip, rest);
      let rev = List.rev_append(prefix, rev);
      switch (change) {
      | Replace(_, count, pieces) =>
        /* Unlike List.drop, split_n fails on a copy that is too short. */
        let (_, suffix) = Util.ListUtil.split_n(count, rest);
        loop(List.rev_append(pieces, rev), suffix, tail);
      | Inside(_, edits) =>
        switch (rest) {
        | [Piece.Tile(t), ...suffix] =>
          let children = List.map2_exn(edits, t.children, ~f=apply);
          loop(
            [
              Piece.Tile({
                ...t,
                children,
              }),
              ...rev,
            ],
            suffix,
            tail,
          );
        | []
        | [Secondary(_) | Grout(_) | Projector(_), ..._] =>
          invalid_arg("EditIdentity.apply: expected the original tile")
        }
      };
    };
  loop([], before, edit);
};
