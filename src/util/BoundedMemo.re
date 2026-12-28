/* Bounded LRU memo tables for structural keys such as whole programs.
   Uses far more buckets than entries so unrelated programs practically never
   share a bucket. Each non-empty bucket keeps its most recently accessed
   entry ahead of an AVL tree of the rest, so repeat lookups and caret moves
   on the newest version of a program compare only against that version,
   never walking older versions that share the bucket. */

let buckets_count = 16384;
let bucket_mask = buckets_count - 1;

type node('k, 'v) = {
  hash: int,
  slot: int,
  key: 'k,
  value: 'v,
  mutable prev: option(node('k, 'v)),
  mutable next: option(node('k, 'v)),
};

type bucket('k, 'v) =
  | Empty
  | Bucket(node('k, 'v), Base.Avltree.t('k, node('k, 'v)));

type table('k, 'v) = {
  buckets: array(bucket('k, 'v)),
  bound: int,
  mutable length: int,
  /* Doubly-linked LRU queue: head is oldest (evicted first), tail is newest. */
  mutable head: option(node('k, 'v)),
  mutable tail: option(node('k, 'v)),
  mutable mutations: int,
};

let create = (~bound: int): table('k, 'v) => {
  buckets: Array.create(~len=buckets_count, Empty),
  bound,
  length: 0,
  head: None,
  tail: None,
  mutations: 0,
};

/* Match Base.Avltree's Poly.compare equality (including NaN), with a
   physical-identity shortcut. */
let same_key = (a: 'k, b: 'k): bool =>
  phys_equal(a, b) || Poly.compare(a, b) == 0;

let push_tail = (t: table('k, 'v), n: node('k, 'v)): unit => {
  n.prev = t.tail;
  n.next = None;
  switch (t.tail) {
  | Some(old_tail) => old_tail.next = Some(n)
  | None => t.head = Some(n)
  };
  t.tail = Some(n);
};

let unlink = (t: table('k, 'v), n: node('k, 'v)): unit => {
  switch (n.prev) {
  | Some(p) => p.next = n.next
  | None => t.head = n.next
  };
  switch (n.next) {
  | Some(q) => q.prev = n.prev
  | None => t.tail = n.prev
  };
  n.prev = None;
  n.next = None;
};

let move_to_tail = (t: table('k, 'v), n: node('k, 'v)): unit =>
  if (Option.is_some(n.next)) {
    unlink(t, n);
    push_tail(t, n);
  };

let find_and_touch = (t: table('k, 'v), h: int, key: 'k): option('v) => {
  let slot = h land bucket_mask;
  switch (t.buckets[slot]) {
  | Empty => None
  | Bucket(mru, rest) =>
    if (mru.hash == h && same_key(mru.key, key)) {
      move_to_tail(t, mru);
      Some(mru.value);
    } else {
      switch (Base.Avltree.find(rest, ~compare=Poly.compare, key)) {
      | None => None
      | Some(n) =>
        let removed = ref(false);
        let rest =
          Base.Avltree.remove(rest, ~removed, ~compare=Poly.compare, n.key);
        let added = ref(false);
        let rest =
          Base.Avltree.add(
            rest,
            ~replace=true,
            ~compare=Poly.compare,
            ~added,
            ~key=mru.key,
            ~data=mru,
          );
        t.buckets[slot] = Bucket(n, rest);
        move_to_tail(t, n);
        Some(n.value);
      };
    }
  };
};

let evict_oldest = (t: table('k, 'v)): unit =>
  switch (t.head) {
  | None => ()
  | Some(oldest) =>
    unlink(t, oldest);
    let slot = oldest.slot;
    switch (t.buckets[slot]) {
    | Empty => ()
    | Bucket(mru, rest) =>
      if (phys_equal(mru, oldest)) {
        switch (Base.Avltree.first(rest)) {
        | None => t.buckets[slot] = Empty
        | Some((promoted_key, promoted)) =>
          let removed = ref(false);
          let rest =
            Base.Avltree.remove(
              rest,
              ~removed,
              ~compare=Poly.compare,
              promoted_key,
            );
          t.buckets[slot] = Bucket(promoted, rest);
        };
      } else {
        let removed = ref(false);
        let rest =
          Base.Avltree.remove(
            rest,
            ~removed,
            ~compare=Poly.compare,
            oldest.key,
          );
        t.buckets[slot] = Bucket(mru, rest);
      }
    };
    t.length = t.length - 1;
    t.mutations = t.mutations + 1;
  };

let insert_fresh = (t: table('k, 'v), h: int, key: 'k, value: 'v): unit =>
  if (t.bound > 0) {
    if (t.length >= t.bound) {
      evict_oldest(t);
    };
    let slot = h land bucket_mask;
    let n = {
      hash: h,
      slot,
      key,
      value,
      prev: None,
      next: None,
    };
    switch (t.buckets[slot]) {
    | Empty => t.buckets[slot] = Bucket(n, Base.Avltree.empty)
    | Bucket(old_mru, rest) =>
      let added = ref(false);
      let rest =
        Base.Avltree.add(
          rest,
          ~replace=true,
          ~compare=Poly.compare,
          ~added,
          ~key=old_mru.key,
          ~data=old_mru,
        );
      t.buckets[slot] = Bucket(n, rest);
    };
    push_tail(t, n);
    t.length = t.length + 1;
    t.mutations = t.mutations + 1;
  };

let general =
    (~hash: 'a => int=Stdlib.Hashtbl.hash, ~bound: int, f: 'a => 'b)
    : ('a => 'b) => {
  let table = create(~bound);
  key => {
    let h = hash(key);
    switch (find_and_touch(table, h, key)) {
    | Some(value) => value
    | None =>
      let m = table.mutations;
      let value = f(key);
      if (table.mutations == m
          || Option.is_none(find_and_touch(table, h, key))) {
        insert_fresh(table, h, key, value);
      };
      value;
    };
  };
};

let by_size =
    (
      ~hash: 'a => int=Stdlib.Hashtbl.hash,
      ~small: int,
      ~large: int,
      ~is_large: ('a, 'b) => bool,
      f: 'a => 'b,
    )
    : ('a => 'b) => {
  let small_t = create(~bound=small);
  let large_t = create(~bound=large);
  key => {
    let h = hash(key);
    switch (find_and_touch(small_t, h, key)) {
    | Some(value) => value
    | None =>
      switch (find_and_touch(large_t, h, key)) {
      | Some(value) => value
      | None =>
        let sm = small_t.mutations;
        let lm = large_t.mutations;
        let value = f(key);
        let reentered =
          small_t.mutations != sm
          && Option.is_some(find_and_touch(small_t, h, key))
          || large_t.mutations != lm
          && Option.is_some(find_and_touch(large_t, h, key));
        if (!reentered) {
          let target = is_large(key, value) ? large_t : small_t;
          insert_fresh(target, h, key, value);
        };
        value;
      }
    };
  };
};
