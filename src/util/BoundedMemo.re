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
type lookup('v) =
  | Hit('v)
  | Miss('v => unit);

let lookup = (~hash, ~find, ~choose) => {
  let inserted = ref(0);
  key => {
    let h = hash(key);
    switch (find(h, key)) {
    | Some(value) => Hit(value)
    | None =>
      let before = inserted^;
      Miss(
        value => {
          let add = choose(key, value);
          if (inserted^ == before || Option.is_none(find(h, key))) {
            add(h, key, value);
            incr(inserted);
          };
        },
      );
    };
  };
};

let compute = (lookup, f, key) =>
  switch (lookup(key)) {
  | Hit(value) => value
  | Miss(save) =>
    let value = f(key);
    save(value);
    value;
  };

let general = (~hash=Stdlib.Hashtbl.hash, ~bound, f) => {
  let (find, add) = table(bound);
  /* Like Core.Memo.general, remember exceptions too. */
  let cached =
    compute(lookup(~hash, ~find, ~choose=(_, _) => add), k =>
      Result.try_with(() => f(k))
    );
  key => Result.ok_exn(cached(key));
};

let lookup_by_size = (~hash, ~small, ~large, ~is_large) => {
  let (small_find, small_add) = table(small);
  let (large_find, large_add) = table(large);
  let find = (h, key) =>
    switch (small_find(h, key)) {
    | Some(_) as hit => hit
    | None => large_find(h, key)
    };
  let choose = (key, value) => is_large(key, value) ? large_add : small_add;
  lookup(~hash, ~find, ~choose);
};

let by_size = (~hash=Stdlib.Hashtbl.hash, ~small, ~large, ~is_large, f) =>
  compute(lookup_by_size(~hash, ~small, ~large, ~is_large), f);
