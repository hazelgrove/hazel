/* An entry holds a program and what was read of it (its parse, its
   completion), and every edit makes a new program, so only a few large ones
   are kept. Many small ones are asked for at once: the code blocks of a lesson
   at every draw, an exercise's cells at every key. Every table of whole
   programs is made here, so all obey the same bounds. [is_large] is asked of a
   new entry's key and value, never on a hit. */
let by_size = (~is_large: ('a, 'b) => bool, f: 'a => 'b): ('a => 'b) => {
  open Core.Hash_queue;
  let table = () => create(Core.Hashtbl.Hashable.poly);
  let (small, large) = (table(), table());
  key =>
    switch (lookup_and_move_to_back(small, key)) {
    | Some(value) => value
    | None =>
      switch (lookup_and_move_to_back(large, key)) {
      | Some(value) => value
      | None =>
        let value = f(key);
        let (table, bound) =
          is_large(key, value) ? (large, 8) : (small, 64);
        if (length(table) >= bound) {
          ignore(dequeue_front(table));
        };
        ignore(enqueue_back(table, key, value));
        value;
      }
    };
};

let is_large = Segment.has_more_pieces(~than=1000);
