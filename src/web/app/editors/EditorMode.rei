/* The top-level editor modes. */
[@deriving (show({ with_path: false }), sexp, yojson, eq, enumerate)]
type t =
  | Scratch
  | Documentation
  | Exercises
  | Config
  | Tutorial;
