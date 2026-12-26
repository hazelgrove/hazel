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

/* A bounded polymorphic hash sees only the start of the program. A
   change near the end then compares the whole program with each old
   one, on lookup and again on insertion. Mix in the top-level tokens.
   The complete original key still decides equality, including nested
   pieces, whitespace, masks and IDs. */
let incremental = (~segment, f) => {
  let index = key => {
    let stamp =
      List.fold(segment(key), ~init=0, ~f=(h, p) =>
        switch ((p: Piece.t)) {
        | Tile(t) =>
          switch (Tile.single_token(t)) {
          | Some(token) => h * 31 + String.hash(token)
          | None => h
          }
        | _ => h
        }
      );
    (stamp, key);
  };
  let is_large = ((_, key), _) => is_large(segment(key));
  let get =
    memo(~is_large, (find, prev, (_, key)) =>
      f(Option.bind(prev, ~f=k => find(index(k))), key)
    );
  (~previous=?, key) => get(previous, index(key));
};

let hinted = (~is_large, f) =>
  memo(~is_large, (_, hint, key) => f(hint, key));

let by_size = (~segment, f: 'a => 'b): ('a => 'b) => {
  let memo = incremental(~segment, (_, key) => f(key));
  key => memo(key);
};
