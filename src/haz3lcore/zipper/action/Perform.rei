[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type state = {
  zipper: Zipper.t,
  col_target: option(int),
};
let reindent_zipper: (~root: Sort.t, Zipper.t) => Zipper.t;
/* An Action is a request to the editor. Even with the same zipper it
   can read the copied segment (Paste) or an owed space and mint ids
   from the session counter. Some requests also consult the current
   layout, type information or elaboration. Replaying the request alone
   therefore does not reproduce the source pieces. Use
   EditIdentity.between on the two semantic sources to record the edit. */
let go:
  (
    ~check_rename: Rename.check=?,
    ~settings: Language.CoreSettings.t,
    ~statics: CachedStatics.t,
    ~syntax: CachedSyntax.t,
    ~missing_shards: list(Tile.t)=?,
    ~root: Sort.t,
    Action.t,
    state
  ) =>
  Action.Result.t(Zipper.t);
