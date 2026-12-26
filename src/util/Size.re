open Sexplib.Std;
open Ppx_yojson_conv_lib.Yojson_conv;

/* The extent of a rectangle on the character grid: [width] in columns and
 * [height] in rows. Unlike a Point.t, which is a position, a size counts
 * rows: one line of content has height 1. */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t = {
  width: int,
  height: int,
};

let zero = {
  width: 0,
  height: 0,
};
