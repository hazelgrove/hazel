/* A list that grows at its end, and that joins with another in time
   proportional to the shorter of the two. For what is collected bottom-up:
   where nearly everything comes from one side at each level, `@` copies it
   again and again, whichever side is the long one. */

/* Shown and serialized as the list. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type t('a);

let empty: t('a);
let add_last: (t('a), 'a) => t('a);

/* append(first, last) */
let append: (t('a), t('a)) => t('a);

let map: (t('a), ~f: 'a => 'b) => t('b);
let fold_rev: (t('a), ~init: 'b, ~f: ('b, 'a) => 'b) => 'b;
let of_list: list('a) => t('a);
let to_list: t('a) => list('a);

/* The last one first */
let to_list_rev: t('a) => list('a);
