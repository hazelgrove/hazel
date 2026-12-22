/* A Merkle-hashed set: an equality witness for data accumulated bottom-up,
   such as cache-invalidation keys.

   `union` is O(1): it records a branch instead of merging. `equal` is set
   equality, whatever the order, repeats or shape of the unions: differing
   hashes reject at once, and matching ones compare by shape first, then by
   elements. */

[@deriving (show({ with_path: false }), sexp, yojson)]
type t('a);

let empty: t('a);
let singleton: 'a => t('a);
let union: (t('a), t('a)) => t('a);
let equal: (t('a), t('a)) => bool;
