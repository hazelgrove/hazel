/* What is known of each key, by the key as an object. The table does not keep a
   key: an entry goes when nothing else holds its key, so no table has to be
   emptied or limited in size. Without JavaScript, where there are no such
   tables, nothing is remembered.

   A key must be an object in JavaScript: a record, or a value of a constructor
   with arguments, and not `[]`, say. */
type t('k, 'a);
let on_js: bool;
let create: unit => t('k, 'a);
let find: (t('k, 'a), 'k) => option('a);
let set: (t('k, 'a), 'k, 'a) => unit;
let find_or_add: (t('k, 'a), 'k, unit => 'a) => 'a;
