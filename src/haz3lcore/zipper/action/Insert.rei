/* `~id` overrides the new shard's id, which is otherwise the adjacent
 * monotile's or a fresh one. */
let replace_shard:
  (
    ~auto_indent: bool=?,
    ~id: Util.Id.t=?,
    Util.Direction.t,
    Token.t,
    Zipper.t,
    ~root: Sort.t
  ) =>
  option(Zipper.t);
/* Like replace_shard but without cursor position adjustment.
 * Used when caret is Inner — the token is replaced in-place
 * and the caret stays inside the right neighbor.
 * For secondary pieces (comments, whitespace), directly swaps
 * the piece in siblings to avoid reassembly introducing grout. */
let replace_shard_inplace:
  (Util.Direction.t, string, ZipperBase.t, ~root: Sort.t) =>
  option(ZipperBase.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type appendability = option((Util.Direction.t, Token.t));
let parens_edge_case: (string, Zipper.t) => bool;
let preserve_grout_id: (string, Zipper.t) => (Util.Id.t, Zipper.t);
let merge_or_noop: (Zipper.t, ~root: Sort.t) => Zipper.t;
let adjust_caret_pos: (~z_final: Zipper.t, ~z_init: Zipper.t) => Zipper.t;
/* Whether a token typed at the caret joins with the one at its right */
let will_join_right: (Token.t, Zipper.t) => bool;
/* With the caret inside `[]`, `()` or `{}`, which is one token: the caret
 * between two brackets, as typing there makes them. None anywhere else. */
let open_empty_brackets: (Zipper.t, ~root: Sort.t) => option(Zipper.t);
/* Text actually covered by the selection: a char-level selection keeps whole
 * boundary pieces in `selection.content`, so trim their unselected parts. */
let selected_text: ZipperBase.t => string;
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
