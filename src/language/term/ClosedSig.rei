/* The items of a closed module signature: each item's type is written in
   terms of the context outside the signature, so no item mentions a sibling
   and the items are independent of one another and of their order. The type
   is abstract so that a closed signature is built only where one is closed
   (Typ.close, a module's synthesized signature, the signature meet); that
   the items are closed is the caller's word, and nothing here checks it.
   The statics tests check it instead: every program they run is walked for
   an open signature in what statics produced (Test_Statics_Prelude,
   check_no_open_sig). */

[@deriving (show({with_path: false}), sexp, yojson, eq)]
type t('a);

/* Items whose types the caller has already written in terms of the context
   outside the signature; they are not checked. */
let of_items: list('a) => t('a);

let items: t('a) => list('a);

let map: ('a => 'b, t('a)) => t('b);

let filter: ('item => bool, t('item)) => t('item);
