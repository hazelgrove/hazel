/* An entry holds a program and what was read of it (its parse, its
   completion), and every edit makes a new program, so only a few large ones
   are kept. Many small ones are asked for at once: the code blocks of a lesson
   at every draw, an exercise's cells at every key. Every table of whole
   programs is made here, so all obey the same bounds. [is_large] is asked of a
   new entry's key and value, never on a hit. */
/* [previous] is a hint on a miss. Keep the parts needed for an edit
   beside the result, subject to exactly the same eviction. Neither the
   previous key nor its value is a link in the new entry. */
let small_bound = 64;
let large_bound = 8;

let memo = (~is_large, f) => {
  open Core.Hash_queue;
  let table = () => create(Core.Hashtbl.Hashable.poly);
  let (small, large) = (table(), table());
  let find = key =>
    switch (lookup_and_move_to_back(small, key)) {
    | Some(_) as found => found
    | None => lookup_and_move_to_back(large, key)
    };
  (hint, key) =>
    switch (find(key)) {
    | Some(value) => value
    | None =>
      let value = f(find, hint, key);
      let (table, bound) =
        is_large(key, value) ? (large, large_bound) : (small, small_bound);
      if (length(table) >= bound) {
        ignore(dequeue_front(table));
      };
      ignore(enqueue_back(table, key, value));
      value;
    };
};

let is_large = Segment.has_more_pieces(~than=1000);

/* On undo or deletion a newly zipped segment can equal one already
   cached, down to the ids. After the first exact hit let the other
   passes compare against that same object. Remember the equivalence
   only for the lifetime of the new zip. No history of stamps. */
let shared = Util.PhysMemo.create();
type key('a) = ('a, Segment.t);

/* A bounded polymorphic hash sees only the start of the program. A
   change near the end then compares the whole program with each old
   one, on lookup and again on insertion. Mix in the top-level tokens.
   The complete original key still decides equality, including nested
   pieces, whitespace, masks and IDs. */
let incremental = f => {
  let index = ((context, original)) => {
    let seg =
      Option.value(Util.PhysMemo.find(shared, original), ~default=original);
    let stamp =
      List.fold(seg, ~init=0, ~f=(h, p) =>
        switch ((p: Piece.t)) {
        | Tile(t) =>
          switch (Tile.single_token(t)) {
          | Some(token) => h * 31 + String.hash(token)
          | None => h
          }
        | Grout(_)
        | Secondary(_)
        | Projector(_) => h
        }
      );
    (stamp, (context, seg));
  };
  let is_large = ((_, (_, seg)), _) => is_large(seg);
  let get =
    memo(
      ~is_large,
      (find, prev, (_, (_, seg) as key)) => {
        let prior =
          Option.bind(prev, ~f=k => find(index(k))) |> Option.map(~f=snd);
        (seg, f(prior, key));
      },
    );
  (~previous=?, (_, original) as key) => {
    let (saved, value) = get(previous, index(key));
    /* Record the first representative, even on a miss (itself).
       Later hits cannot link representatives into a chain. */
    ignore(Util.PhysMemo.find_or_add(shared, original, ~compute=() => saved));
    value;
  };
};

let hinted = (~is_large, f) =>
  memo(~is_large, (_, hint, key) => f(hint, key));

let by_size = f => {
  let memo = incremental((_, key) => f(key));
  key => memo(key);
};
