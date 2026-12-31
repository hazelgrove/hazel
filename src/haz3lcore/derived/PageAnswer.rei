[@deriving (show({ with_path: false }), sexp, yojson)]
type answer('a) =
  | NotAsked
  | Pending(int)
  | Current(int, 'a);
