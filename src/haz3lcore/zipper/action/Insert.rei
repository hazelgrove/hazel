let expansion: (Sort.t, Token.t, Zipper.t) => (Label.t, Util.Direction.t);
let effective_sort: (Token.t, Zipper.t, ~root: Sort.t) => Sort.t;
let insert_indentation_spaces:
  (~linebreak_id: Util.Id.t, Zipper.t) => Zipper.t;
let insert_shard_core:
  (
    ~put_down: (Segment.t, Zipper.t) => Zipper.t,
    ~auto_indent: bool,
    ~id: Util.Id.t,
    Token.t,
    Zipper.t,
    ~root: Sort.t
  ) =>
  Zipper.t;
let insert_shard:
  (
    ~auto_indent: bool=?,
    ~id: Util.Id.t,
    ~d: Util.Direction.t,
    Token.t,
    Zipper.t,
    ~root: Sort.t
  ) =>
  Zipper.t;
let replace_shard:
  (~auto_indent: bool=?, Util.Direction.t, Token.t, Zipper.t, ~root: Sort.t) =>
  option(Zipper.t);
let insert_shard_inplace:
  (~id: Util.Id.t, Token.t, Zipper.t, ~root: Sort.t) => Zipper.t;
let replace_shard_inplace:
  (Util.Direction.t, Token.t, Zipper.t, ~root: Sort.t) => option(Zipper.t);
let keep_caret_inside_on_append: Zipper.t => bool;
[@deriving (show({with_path: false}), sexp, yojson)]
type appendability = option((Util.Direction.t, Token.t));
let parens_edge_case: (string, Zipper.t) => bool;
let has_complete_multishard_right_sibling: Zipper.t => bool;
let sibling_appendability: (string, Zipper.t) => appendability;
let preserve_grout_id: (string, Zipper.t) => (Util.Id.t, Zipper.t);
let grout_for_suppressed_space: (Zipper.t, ~root: Sort.t) => option(Grout.t);
let move_into_string_or_comment: (string, Zipper.t) => Zipper.t;
let split:
  (~auto_indent: bool, Zipper.t, string, int, Token.t, ~root: Sort.t) =>
  option(Zipper.t);
let will_merge: Zipper.t => option((Token.t, Token.t));
let merge_or_noop: (Zipper.t, ~root: Sort.t) => Zipper.t;
let adjust_caret_pos: (~z_final: Zipper.t, ~z_init: Zipper.t) => Zipper.t;
let insert_or_append:
  (~auto_indent: bool, string, Zipper.t, ~root: Sort.t) => option(Zipper.t);
let is_opening_delimiter: Token.t => bool;
let delimiter_label: string => Label.t;
let wrap_balanced: (string, Zipper.t, ~root: Sort.t) => Zipper.t;
let segment_text: Segment.t => string;
let selected_text: Zipper.t => string;
let is_valid_quote_content: (string, string) => bool;
let wrap_quote:
  (~auto_indent: bool, string, Zipper.t, ~root: Sort.t) => option(Zipper.t);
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
