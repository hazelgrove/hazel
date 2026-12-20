/* A row and column in the editor's text layout. */

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type row = int;
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type col = int;
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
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
/* Row first, then column. */
let comp: (t, t) => comparison;
let compare: (t, t) => int;
/* Compares two coordinates in the order `Direction` moves: Right compares
   them as given, Left reversed. */
let dcomp: (Direction.t, int, int) => comparison;
