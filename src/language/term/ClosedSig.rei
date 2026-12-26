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
/* Names omitted from a synthesized signature, for projection diagnostics
   only. A private binding has no type or definition in this interface. */
let of_items: (~private_names: list(string)=?, list('a)) => t('a);
let is_private: (t('a), string) => bool;

let items: t('a) => list('a);

let map: ('a => 'b, t('a)) => t('b);

let filter: ('item => bool, t('item)) => t('item);
