[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type status_variant =
  | Unique
  | Duplicate;
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t =
  | TypeExpected
  | LabelExpected(status_variant, list(LabeledTuple.label))
  | LabelProjectionExpected(option(list(LabeledTuple.label)))
  | ModuleMemberExpected({
      members: list(Var.t),
      submodule: bool,
      unnameable: list(Var.t),
    })
  | ProductExpected
  | ConstructorExpected(status_variant, Typ.t)
  | VariantExpected(status_variant, Typ.t);
