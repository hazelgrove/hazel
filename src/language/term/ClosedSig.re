open Util;

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type cast =
  | Check
  | Keep(list(string))
  | Sealed(list(string));

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t('a) = {
  items: list('a),
  cast,
};

let of_items = items => {
  items,
  cast: Check,
};
let items = s => s.items;
let keeping = (~unchanged, items) => {
  items,
  cast: Keep(unchanged),
};
let keeps = (s, name) =>
  switch (s.cast) {
  | Keep(names) => List.mem(names, name, ~equal=String.equal)
  | Check
  | Sealed(_) => false
  };
let sealed = (~assumed, s) => {
  ...s,
  cast: Sealed(assumed),
};
let guard = s =>
  switch (s.cast) {
  | Sealed(assumed) => Some(assumed)
  | Check
  | Keep(_) => None
  };

let map = (f, s) => {
  ...s,
  items: List.map(s.items, ~f),
};

let stable_sort = (~compare, s) =>
  List.is_sorted(s.items, ~compare)
    ? s
    : {
      ...s,
      items: List.stable_sort(s.items, ~compare),
    };

let filter = (f, s) => {
  ...s,
  items: List.filter(s.items, ~f),
};
