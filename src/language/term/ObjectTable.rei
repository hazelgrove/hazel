/* What is known of each object of type 'k, by the object itself and not by what
   it holds. The table holds no object that nothing else does. Without
   JavaScript, where there are no such tables, nothing is remembered. */
type t('k, 'a);

/* Costs nothing until something is asked of it. */
let create: unit => t('k, 'a);
let find: (t('k, 'a), 'k) => option('a);
let set: (t('k, 'a), 'k, 'a) => unit;
let find_or_add: (t('k, 'a), 'k, unit => 'a) => 'a;
