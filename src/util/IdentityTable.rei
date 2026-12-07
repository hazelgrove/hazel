/* A table keyed by the identity of an object, in a JS WeakMap: an entry
   lives only as long as its key. Immediate keys (ints, constant
   constructors, []) are never remembered. See IdentityTable.re. */
type t('k, 'v);

let create: unit => t('k, 'v);
let find_opt: (t('k, 'v), 'k) => option('v);
let replace: (t('k, 'v), 'k, 'v) => unit;
let remove: (t('k, 'v), 'k) => unit;
let clear: t('k, 'v) => unit;
