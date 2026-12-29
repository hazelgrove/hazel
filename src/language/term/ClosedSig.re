open Util;

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t('a) = {
  items: list('a),
  sealed: bool,
};

let of_items = items => {
  items,
  sealed: false,
};
let items = s => s.items;
let sealed = s => {
  ...s,
  sealed: true,
};
let is_sealed = s => s.sealed;

let map = (f, s) => {
  ...s,
  items: List.map(s.items, ~f),
};

let filter = (f, s) => {
  ...s,
  items: List.filter(s.items, ~f),
};
