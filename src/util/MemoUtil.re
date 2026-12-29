/* An entry holds a program and its derived data, and every edit makes a new
   program, so only a few large ones are kept. Many small ones are asked for
   at once: the code blocks of a lesson at every draw, an exercise's cells at
   every key, or probe samples. Every table of whole programs uses this helper
   so all obey the same two-tier LRU bounds.
   [is_large] is asked of a new entry's key and value, never on a hit. */
let by_size =
    (
      ~small_bound=64,
      ~large_bound=8,
      ~is_large: ('a, 'b) => bool,
      f: 'a => 'b,
    )
    : ('a => 'b) => {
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
          is_large(key, value)
            ? (large, large_bound) : (small, small_bound);
        if (length(table) >= bound) {
          ignore(dequeue_front(table));
        };
        ignore(enqueue_back(table, key, value));
        value;
      }
    };
};
