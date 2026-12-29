module Lru = {
  type t('k, 'v) = {
    bound: int,
    queue: Core.Hash_queue.t('k, 'v),
  };

  let create =
      (~bound: int, key: (module Core.Hashtbl.Hashable.Key with type t = 'k))
      : t('k, 'v) => {
    bound: Int.max(1, bound),
    queue: Core.Hash_queue.create(Core.Hashtbl.Hashable.of_key(key)),
  };

  let find = (t: t('k, 'v), key: 'k): option('v) =>
    Core.Hash_queue.lookup_and_move_to_back(t.queue, key);

  let mem = (t: t('k, 'v), key: 'k): bool =>
    Core.Hash_queue.mem(t.queue, key);

  let set = (t: t('k, 'v), ~key: 'k, ~data: 'v): unit => {
    switch (Core.Hash_queue.remove(t.queue, key)) {
    | `Ok
    | `No_such_key => ()
    };
    while (Core.Hash_queue.length(t.queue) >= t.bound) {
      ignore(Core.Hash_queue.dequeue_front(t.queue));
    };
    ignore(Core.Hash_queue.enqueue_back(t.queue, key, data));
  };

  let remove = (t: t('k, 'v), key: 'k): unit =>
    ignore(Core.Hash_queue.remove(t.queue, key));

  let clear = (t: t('k, 'v)): unit => Core.Hash_queue.clear(t.queue);

  let length = (t: t('k, 'v)): int => Core.Hash_queue.length(t.queue);
};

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
  let lookup = (q, key) =>
    is_empty(q) ? None : lookup_and_move_to_back(q, key);
  key =>
    switch (lookup(small, key)) {
    | Some(value) => value
    | None =>
      switch (lookup(large, key)) {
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
