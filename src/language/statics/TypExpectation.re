[@deriving (show({with_path: false}), sexp, yojson, eq)]
type status_variant =
  | Unique
  | Duplicate;

[@deriving (show({with_path: false}), sexp, yojson, eq)]
type t =
  | TypeExpected
  | ProductExpected
  | ConstructorExpected(status_variant, Ty.t)
  | VariantExpected(status_variant, Ty.t);
