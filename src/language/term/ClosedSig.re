open Util;

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t('a) = {
  items: list('a),
  private_names: list(string),
};

let of_items = (~private_names=[], items) => {
  items,
  private_names,
};
let items = closed => closed.items;
let is_private = (closed, name) =>
  List.mem(closed.private_names, name, ~equal=String.equal);
let map = (f, closed) => {
  ...closed,
  items: List.map(closed.items, ~f),
};
let filter = (f, closed) => {
  ...closed,
  items: List.filter(closed.items, ~f),
};
