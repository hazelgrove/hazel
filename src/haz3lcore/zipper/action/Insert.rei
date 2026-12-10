let replace_shard:
  (~auto_indent: bool=?, Util.Direction.t, Token.t, Zipper.t, ~root: Sort.t) =>
  option(Zipper.t);
[@deriving (show({with_path: false}), sexp, yojson)]
type appendability = option((Util.Direction.t, Token.t));
let parens_edge_case: (string, Zipper.t) => bool;
let preserve_grout_id: (string, Zipper.t) => (Util.Id.t, Zipper.t);
let merge_or_noop: (Zipper.t, ~root: Sort.t) => Zipper.t;
let adjust_caret_pos: (~z_final: Zipper.t, ~z_init: Zipper.t) => Zipper.t;
let try_wrap_selection:
  (~auto_indent: bool=?, string, Zipper.t, ~root: Sort.t) => option(Zipper.t);
let go:
  (
    ~auto_indent: bool=?,
    ~ci: option(Language.Info.t)=?,
    string,
    Zipper.t,
    ~root: Sort.t
  ) =>
  option(Zipper.t);
