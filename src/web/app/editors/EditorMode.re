/* The top-level editor modes. Defined here, beneath Settings, so settings that
   vary by mode (e.g. which sidebar panel is open) can be keyed on it;
   Editors.Model.mode re-exports it. */
[@deriving (show({ with_path: false }), sexp, yojson, eq, enumerate)]
type t =
  | Scratch
  | Documentation
  | Exercises
  | Config
  | Tutorial;
