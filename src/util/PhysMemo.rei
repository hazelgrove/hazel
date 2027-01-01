/* What was computed from a value, remembered for as long as that very value,
   not just one equal to it, is in use. For work repeated on values that stay
   the same from render to render. */
type t('key, 'result);
let create: unit => t('key, 'result);
let find: (t('key, 'result), 'key) => option('result);
let set: (t('key, 'result), 'key, 'result) => unit;
/* `key` must be all that `compute` depends on. */
let find_or_add:
  (t('key, 'result), 'key, ~compute: unit => 'result) => 'result;
let clear: t('key, 'result) => unit;
