/* Keep the latest version of each program easy to find, even when other
   programs intervene. Index by the full hash so a collision in the table
   compares only integers. Distinct keys with the same hash (in particular
   edits far from the start of a segment) still need structural comparison. */
module Queue = Core.Doubly_linked;

type entry('k, 'v) = {
  key: 'k,
  value: 'v,
  position: Queue.Elt.t((int, 'k)),
};

type bucket('k, 'v) = {
  mutable latest: entry('k, 'v),
  mutable older: Map.Poly.t('k, entry('k, 'v)),
};

let promote = (bucket, entry) => {
  let last = bucket.latest;
  bucket.older = Map.set(bucket.older, ~key=last.key, ~data=last);
  bucket.latest = entry;
};

let table = bound => {
  let order = Queue.create();
  let buckets = Int.Table.create(~size=1024, ());
  let find = (h, key) =>
    Option.bind(
      Hashtbl.find(buckets, h),
      ~f=bucket => {
        let entry =
          if (Poly.compare(key, bucket.latest.key) == 0) {
            Some(bucket.latest);
          } else {
            Option.map(
              Map.find(bucket.older, key),
              ~f=entry => {
                bucket.older = Map.remove(bucket.older, key);
                promote(bucket, entry);
                entry;
              },
            );
          };
        Option.map(
          entry,
          ~f=entry => {
            Queue.move_to_back(order, entry.position);
            entry.value;
          },
        );
      },
    );
  let add = (h, key, value) =>
    if (bound > 0) {
      if (Queue.length(order) == bound) {
        let (old_hash, old_key) =
          Queue.remove_first(order) |> Option.value_exn;
        let bucket = Hashtbl.find_exn(buckets, old_hash);
        /* The oldest entry can be latest only in a singleton bucket. */
        if (Map.is_empty(bucket.older)) {
          Hashtbl.remove(buckets, old_hash);
        } else {
          bucket.older = Map.remove(bucket.older, old_key);
        };
      };
      let entry = {
        key,
        value,
        position: Queue.insert_last(order, (h, key)),
      };
      switch (Hashtbl.find(buckets, h)) {
      | None =>
        Hashtbl.set(
          buckets,
          ~key=h,
          ~data={
            latest: entry,
            older: Map.Poly.empty,
          },
        )
      | Some(bucket) => promote(bucket, entry)
      };
    };
  (find, add);
};

/* A nested call can fill the same key. Don't insert a second queue entry
   for it, or evict another result to make space. */
let memo = (~hash, ~find, ~choose, f) => {
  let inserted = ref(0);
  key => {
    let h = hash(key);
    switch (find(h, key)) {
    | Some(value) => value
    | None =>
      let before = inserted^;
      let value = f(key);
      let add = choose(key, value);
      if (inserted^ == before || Option.is_none(find(h, key))) {
        add(h, key, value);
        incr(inserted);
      };
      value;
    };
  };
};

let general = (~hash=Stdlib.Hashtbl.hash, ~bound, f) => {
  let (find, add) = table(bound);
  /* Like Core.Memo.general, remember exceptions too. */
  let cached =
    memo(
      ~hash,
      ~find,
      ~choose=(_, _) => add,
      k => Result.try_with(() => f(k)),
    );
  key => Result.ok_exn(cached(key));
};

let by_size = (~hash=Stdlib.Hashtbl.hash, ~small, ~large, ~is_large, f) => {
  let (small_find, small_add) = table(small);
  let (large_find, large_add) = table(large);
  let find = (h, key) =>
    switch (small_find(h, key)) {
    | Some(_) as hit => hit
    | None => large_find(h, key)
    };
  let choose = (key, value) => is_large(key, value) ? large_add : small_add;
  memo(~hash, ~find, ~choose, f);
};

module Lru = {
  type t('k, 'v) = {
    bound: int,
    queue: Core.Hash_queue.t('k, 'v),
  };

  let create =
      (~bound: int, key: (module Core.Hashtbl.Hashable.Key with type t = 'k))
      : t('k, 'v) => {
    bound: Int.max(0, bound),
    queue: Core.Hash_queue.create(Core.Hashtbl.Hashable.of_key(key)),
  };

  let find = (t: t('k, 'v), key: 'k): option('v) =>
    Core.Hash_queue.lookup_and_move_to_back(t.queue, key);

  let mem = (t: t('k, 'v), key: 'k): bool =>
    Core.Hash_queue.mem(t.queue, key);

  let set = (t: t('k, 'v), ~key: 'k, ~data: 'v): unit =>
    if (t.bound > 0) {
      ignore(Core.Hash_queue.remove(t.queue, key));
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
