/* The items of a closed module signature: each item's type is written in
   terms of the context outside the signature, and refers to a sibling by where
   it is (Grammar.member_ref) and never by name, so an item means the same in
   any order of the items and in any context. The type
   is abstract so that a closed signature is built only where one is closed
   (TypeDecl.close, a module's synthesized signature, the signature meet); that
   the items are closed is the caller's word, and nothing here checks it. */

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t('a);

/* Items whose types the caller has already written so; they are not checked. */
let of_items: list('a) => t('a);

let items: t('a) => list('a);

let map: ('a => 'b, t('a)) => t('b);

let stable_sort: (~compare: ('a, 'a) => int, t('a)) => t('a);

let filter: ('item => bool, t('item)) => t('item);

/* A cast that only drops other members need not recast a value that
   is already of the type declared. Keep the type on the cast either way. */
let keeping: (~unchanged: list(string), list('a)) => t('a);
let keeps: (t('a), string) => bool;

/* A cast may have checked the module but still protect it against
   uses that depend on an unfinished item. Such a cast carries the
   checked signature unchanged and must not check its operand again.
   It remembers which type members a hole supplied incompletely. */
let sealed: (~assumed: list(string), t('a)) => t('a);
let guard: t('a) => option(list(string));
