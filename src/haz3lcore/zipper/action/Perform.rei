[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type state = {
  zipper: Zipper.t,
  col_target: option(int),
};
let reindent_zipper: (~root: Sort.t, Zipper.t) => Zipper.t;
let go:
  (
    ~check_rename: Rename.check=?,
    ~settings: Language.CoreSettings.t,
    ~statics: CachedStatics.t,
    ~syntax: CachedSyntax.t,
    ~root: Sort.t,
    Action.t,
    state
  ) =>
  Action.Result.t(Zipper.t);
