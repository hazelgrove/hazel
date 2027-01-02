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
/* Bottom-up reduction over the set's tree. `remember` is asked at each
   non-empty node so trees that share a subtree reduce it once. */
let fold_tree:
  (
    ~remember: (t('a), unit => 'b) => 'b,
    ~empty: 'b,
    ~leaf: 'a => 'b,
    ~branch: ('b, 'b) => 'b,
    t('a)
  ) =>
  'b;
