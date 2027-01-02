[@deriving (show({ with_path: false }), sexp, yojson)]
type node = {
  info: Language.Statics.Info.t,
  path: list(Language.Id.t),
  children: list(Language.Id.t),
  siblings: list(Language.Id.t),
  sibling_idx: int,
  name: string,
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type t = Language.Id.Map.t(node);
