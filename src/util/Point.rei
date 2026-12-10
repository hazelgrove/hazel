[@deriving (show({with_path: false}), sexp, yojson, eq)]
type row = int;
[@deriving (show({with_path: false}), sexp, yojson, eq)]
type col = int;
[@deriving (show({with_path: false}), sexp, yojson, eq)]
type t = {
  row,
  col,
};
let zero: t;
let mk: (~row: row, ~col: col) => t;
let add: (t, t) => t;
let equals: (t, t) => bool;
type comparison =
  | Exact
  | Under
  | Over;
let comp: ('a, 'a) => comparison;
let compare: ('a, 'a) => int;
let dcomp: (Direction.t, 'a, 'a) => comparison;
