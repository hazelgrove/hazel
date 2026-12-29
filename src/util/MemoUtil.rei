/* Bounded LRU map backed by Core.Hash_queue, for module-level UI/probe
   caches whose entries would otherwise accumulate across a long session. */
module Lru: {
  type t('k, 'v);
  let create:
    (~bound: int, (module Core.Hashtbl.Hashable.Key with type t = 'k)) =>
    t('k, 'v);
  let find: (t('k, 'v), 'k) => option('v);
  let mem: (t('k, 'v), 'k) => bool;
  let set: (t('k, 'v), ~key: 'k, ~data: 'v) => unit;
  let remove: (t('k, 'v), 'k) => unit;
  let clear: t('k, 'v) => unit;
  let length: t('k, 'v) => int;
};

/* Two-tier LRU memoizer for caches that see both small snippets (lesson
   blocks, exercise cells, probe samples) and large whole programs.
   [is_large] is asked of a new entry's key and value on a miss, never on a hit. */
let by_size:
  (
    ~small_bound: int=?,
    ~large_bound: int=?,
    ~is_large: ('a, 'b) => bool,
    'a => 'b,
    'a
  ) =>
  'b;
