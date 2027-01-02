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
/* The place of the caret, for the form that a token typed there has. */
let place: (Zipper.t, ~root: Language.Sort.t) => Form.Expansion.place;
[@deriving (show({ with_path: false }), sexp, yojson)]
type appendability = option((Util.Direction.t, Token.t));
let parens_edge_case: (string, Zipper.t) => bool;
let take_grout:
  (~apart: bool=?, ~accept: Util.Id.t => bool, Zipper.t) =>
  option((Util.Id.t, Zipper.t));
let symbolic_edge: (Util.Direction.t, Token.t, Zipper.t) => bool;
let will_merge: Zipper.t => option((Token.t, Token.t));
let read_on: (Zipper.t, ~root: Sort.t) => Zipper.t;
let merge_or_noop: (Zipper.t, ~root: Sort.t) => Zipper.t;
/* With the caret inside `[]`, `()` or `{}`, which is one token: the caret
 * between two brackets, as typing there makes them. None anywhere else. */
let open_empty_brackets: (Zipper.t, ~root: Sort.t) => option(Zipper.t);
/* Text actually covered by the selection: a char-level selection keeps whole
 * boundary pieces in `selection.content`, so trim their unselected parts.
 * As it goes between the given quotes. */
let selected_text: (string, ZipperBase.t) => string;
let is_valid_quote_content: (string, string) => bool;
let try_wrap_selection:
  (~auto_indent: bool=?, string, Zipper.t, ~root: Sort.t) => option(Zipper.t);
/* What it leaves is not settled: see Settle. With [apart] the character joins
 * no token before it and fills no hole there. Perform supplies [split_literal]
 * for a selection that becomes code. The reader itself only types keys. */
let go:
  (
    ~auto_indent: bool=?,
    ~apart: bool=?,
    ~split_literal: (string, Zipper.t, ~root: Sort.t) => option(Zipper.t)=?,
    string,
    Zipper.t,
    ~root: Sort.t
  ) =>
  option(Zipper.t);
let insert_inside:
  (~auto_indent: bool, Zipper.t, string, (string, string), ~root: Sort.t) =>
  option(Zipper.t);
