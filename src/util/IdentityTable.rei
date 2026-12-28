/* A table keyed by the identity of an object, in a JS WeakMap: an entry
   lives only as long as its key. Keys that are not JS objects (ints,
   constant constructors, [], floats, strings, big integers) are never
   remembered. See IdentityTable.re. */
type t('k, 'v);

/* Backend support for clients whose fallback skips hashing entirely. */
let on_js: bool;
let create: unit => t('k, 'v);
let find_opt: (t('k, 'v), 'k) => option('v);
let replace: (t('k, 'v), 'k, 'v) => unit;
let remove: (t('k, 'v), 'k) => unit;
let clear: t('k, 'v) => unit;
/* Whether the table has made its WeakMap: only replace makes it. */
let allocated: t('k, 'v) => bool;
let find_or_add: (t('k, 'v), 'k, ~compute: unit => 'v) => 'v;
