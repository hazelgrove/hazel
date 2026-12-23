[@deriving (show({ with_path: false }), sexp, yojson)]
type frame = {
  id: Util.Id.t,
  name: option(string),
  fn_def_id: option(Util.Id.t),
};
let equal_frame: (frame, frame) => bool;
[@deriving (show({ with_path: false }), sexp, yojson)]
type t = list(frame);
let equal: (t, t) => bool;
let equal_with_functions: (t, t) => bool;
let ids_of_stack: t => list(Util.Id.t);
/* The stack with the application's frame on top: `callee`, the call's own
   frame, when known (a call site's sample carries it), otherwise a nameless
   one. */
let extend: (~callee: option(frame), Util.Id.t, t) => t;
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type elided_value =
  | Opaque
  | Val(DHExp.t);
let add_entry: (t, frame) => t;
let empty: t;
