/* What is known of each object of type 'k, by the object itself and not by what
   it holds. The table holds no object that nothing else does. Without
   JavaScript, where there are no such tables, nothing is remembered.

   VALID. An object never changes, so what depends on it alone holds for good.
   What depends on more, as on what the names in it mean, holds only as long as
   that is the same: each table says beside it what that is. An object's ids are
   part of it, and two objects that are alike are two keys. */
type t('k, 'a);

/* Whether the runtime supports JS object identity tables. */
let on_js: bool;

/* Costs nothing until something is asked of it. */
let create: unit => t('k, 'a);
let find: (t('k, 'a), 'k) => option('a);
let set: (t('k, 'a), 'k, 'a) => unit;
let find_or_add: (t('k, 'a), 'k, unit => 'a) => 'a;
