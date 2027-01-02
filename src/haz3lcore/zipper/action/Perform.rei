[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type state = {
  zipper: Zipper.t,
  col_target: option(int),
};
let at_line_leading_whitespace: Zipper.t => bool;
let reindent_zipper: (~root: Sort.t=?, Zipper.t) => Zipper.t;
/* A pane bounds the operands of a command. Its result still belongs
   to the program: put the pieces back before repairing syntax. */
type scope = {
  anchor: Language.Id.t,
  view: Zipper.t,
  layout: CachedSyntax.t,
  sort: Sort.t,
  put: Zipper.t => Zipper.t,
  neighbours: bool,
};
let go:
  (
    ~scope: scope=?,
    ~settings: Language.CoreSettings.t,
    ~statics: CachedStatics.t,
    ~syntax: CachedSyntax.t,
    ~root: Sort.t,
    Action.t,
    state
  ) =>
  Action.Result.t(Zipper.t);
