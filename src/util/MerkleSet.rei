/* A Merkle-hashed set: an equality witness for data accumulated bottom-up,
   such as cache-invalidation keys.

   `union` is O(1): it records a branch instead of merging, so the
   construction shape is part of the value and of its hash. `equal` rejects
   on differing hashes and confirms matching ones structurally, so it has no
   false positives; sets with equal members built by different unions may
   compare unequal, which costs only a cache miss. Unions are expected to be
   disjoint. */

[@deriving (show({ with_path: false }), sexp, yojson)]
type t('a);

let empty: t('a);
let singleton: 'a => t('a);
let union: (t('a), t('a)) => t('a);
let equal: (t('a), t('a)) => bool;
let is_empty: t('a) => bool;
/* `remember` is asked at each subtree and can keep its answer for this `f`, so
   that trees which share the subtree go through it once. */
let exists:
  (~remember: (t('a), unit => bool) => bool, t('a), ~f: 'a => bool) => bool;
