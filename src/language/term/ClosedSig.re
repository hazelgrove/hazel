open Util;

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t('a) = {
  items: list('a),
  guard: option(list(string)),
};

let of_items = items => {
  items,
  guard: None,
};
let items = s => s.items;
let sealed = (~assumed, s) => {
  ...s,
  guard: Some(assumed),
};
let guard = s => s.guard;

let map = (f, s) => {
  ...s,
  items: List.map(s.items, ~f),
};

let filter = (f, s) => {
  ...s,
  items: List.filter(s.items, ~f),
};
