/* Bounded LRU memo tables for structural keys such as whole programs.
   The hash must agree on keys equal under Poly.compare. Use a custom hash
   for keys of which the default sees too little. A zero bound disables storage.
   [general] caches exceptions as Core.Memo.general does. */

let general: (~hash: 'a => int=?, ~bound: int, 'a => 'b, 'a) => 'b;

/* Partition entries between two bounded LRU tables so a few large programs
   cannot be evicted by many small ones (or crowd them out). [is_large] is
   asked of a new entry's key and value, never on a hit. */
let by_size:
  (
    ~hash: 'a => int=?,
    ~small: int,
    ~large: int,
    ~is_large: ('a, 'b) => bool,
    'a => 'b,
    'a
  ) =>
  'b;

/* Bounded LRU table for module-level UI/probe state that would otherwise
   grow without bound across a long session. A zero bound disables storage. */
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
