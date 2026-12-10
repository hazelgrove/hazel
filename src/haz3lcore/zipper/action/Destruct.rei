let capture: Zipper.t => Zipper.t;
let leading_whitespace_context: Zipper.t => option((int, Util.Id.t));
let left_neighbor_is_whitespace: Zipper.t => bool;
let delete: (Util.Direction.t, Zipper.t) => option(Zipper.t);
let unwrap_quote:
  (Util.Direction.t, Token.t, Zipper.t, ~root: Sort.t) => option(Zipper.t);
let outer: (Util.Direction.t, Zipper.t, ~root: Sort.t) => option(Zipper.t);
let rm_nth_right: (int, string, Zipper.t, ~root: Sort.t) => option(Zipper.t);
let inner_left: (int, Zipper.t, ~root: Sort.t) => option(Zipper.t);
let is_last_inner_pos: (string, int) => bool;
let inner_right: (int, Zipper.t, ~root: Sort.t) => option(Zipper.t);
let destruct: (Util.Direction.t, Zipper.t, ~root: Sort.t) => option(Zipper.t);
let delete_spaces: (int, Zipper.t) => option(Zipper.t);
let hungry_delete: (Zipper.t, bool) => option(Zipper.t);
let delete_token: (Util.Direction.t, Zipper.t) => option(Zipper.t);
let destruct_with_cleanup:
  (Util.Direction.t, Zipper.t, ~root: Sort.t) => option(Zipper.t);
let delete_to_line_start: (Zipper.t, ~root: Sort.t) => option(Zipper.t);
let go_local:
  (Util.Direction.t, Action.chunkiness, Zipper.t, ~root: Sort.t) =>
  option(Zipper.t);
let go: (Action.destruct, Zipper.t, ~root: Sort.t) => option(Zipper.t);
