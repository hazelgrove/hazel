/* The extent of a rectangle on the character grid: a width in columns and
   a height in rows, so one line of content has height 1. */

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t = {
  width: int,
  height: int,
};
let zero: t;
