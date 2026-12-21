open Util;

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t('a) = list('a);

let of_items = items => items;

let items = closed => closed;

let map = (f, items) => List.map(items, ~f);

let filter = (f, items) => List.filter(items, ~f);
