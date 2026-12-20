[@deriving (show({ with_path: false }), sexp, yojson)]
type action =
  | TurnOffDynamics
  | ClearStore;
let go: unit => unit;
