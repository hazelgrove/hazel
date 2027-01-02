[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t = string;
[@deriving (show({ with_path: false }), sexp, yojson)]
type bad_token_cls =
  | Other
  | BadInt;
let compare: (string, string) => int;
let sort_uniq: list(string) => list(string);
let match: (Util.StringUtil.regexp, string) => bool;
let regexp: string => Util.StringUtil.regexp;
let prefixes: string => list(string);
let abbreviate: (int, string) => string;
let length: string => int;
let append: (string, string) => string;
let rm_nth: (string, int) => string;
let rm_edge: (Util.Direction.t, string) => string;
let split_nth: (string, int) => (string, string);
let insert_nth: (int, string, string) => string;
let to_list: string => list(string);
let of_list: list(string) => string;
let empty: string;
let space: string;
let linebreak: string;
let comment: t => option(Secondary.secondary_content);
let is_block: t => bool;
/* Only a matched block lets code follow on the same line. */
let ends_line: Secondary.secondary_content => bool;
let comment_close: t => string;
let is_comment_close: t => bool;
let is_comment: string => bool;
let is_comment_delim: string => bool;
let is_secondary: string => bool;
let is_string: string => bool;
let empty_string: string;
let is_string_delim: string => bool;
let delims: t => (t, t);
let strip_quotes: (~quote: string=?, string) => string;
let string_quote: string => string;
let column_to_grapheme_index: (string, int) => int;
let prefix_columns: (t, int) => int;
let columns: string => int;
let bounding_box: t => Util.Point.t;
let is_quoted_label: string => bool;
let label_delim: string;
let is_quoted_label_delim: string => bool;
let label_quote: string => string;
let is_quoted: t => bool;
let closing_quote: (string, t) => bool;
let is_string_or_comment: string => bool;
let in_code: string => string;
let is_quote_delim: string => bool;
let is_string_or_comment_delim: string => bool;
/* Number of leading ASCII spaces in one line of a token's text. */
let leading_spaces: t => int;
/* Re-indent the continuation rows (every line after the first) of a
   multiline comment: f(i, line) is line i's new count of leading spaces. */
let map_continuation_indents: (~f: (int, t) => int, t) => t;
/* Continuation rows sit at absolute columns, so when a comment's opening
   `#` moves by delta they move with it, stopping at column 0. Blank rows
   are not padded. */
let shift_continuation_rows: (int, t) => t;
/* Where grapheme offset k of `before` lands in `after`, when the two
   differ only in the leading spaces of their lines. */
let realign_offset: (~before: t, ~after: t, int) => int;
/* Source indentation is recomputed for code, but leading whitespace inside
   a comment is content: a continuation row loses only as much as the row
   its comment opened on, so it keeps its place relative to the `#`. Scan
   ASCII delimiters without changing UTF-8 bytes; hashes in strings or
   quoted labels must not open comments. */
let trim_leading_code_whitespace: t => t;
/* [Some c] when a grapheme cluster begins with a quote delimiter (double
   quote or backtick), whatever trailing marks follow it. */
let quote_of_cluster: string => option(char);
let has_quote: string => bool;
/* [Some c] when the typing parser splits a leading ASCII delimiter [c] from
   trailing marks. Quotes always split; `#` splits except in wide emoji
   clusters such as `#️⃣`. */
let delimiter_of_cluster: string => option(char);
/* [before] and [after] are the surviving sides of a literal containing the
   paste, so strings stay verbatim across comments and nested blocks. */
let nfc_outside_strings:
  (~before: string=?, ~after: string=?, string) => string;
let true_: string;
let false_: string;
let is_bool: string => bool;
let undefined: string;
let is_undefined: string => bool;
let wild: string;
let is_wild: string => bool;
let is_keyword: string => bool;
/* [is_keyword], plus the keywords reserved only in type position (`poly`,
   `abs`, `rec`) when [sort] is a type sort. */
let is_keyword_for_sort: (Sort.t, string) => bool;
let is_wordish: t => bool;
let is_symbolic: t => bool;
let operator_chars: string;
let is_potential_operand: string => bool;
let is_potential_operator: string => bool;
let operator_extends: (~delimiter: t, t) => bool;
let begins_with_potential_operator: string => bool;
let is_int: string => bool;
let is_float: string => bool;
let is_livelit: string => bool;
let parse_livelit: string => string;
let is_var: string => bool;
/* is_var without a module qualifier */
let is_unqualified_var: string => bool;
let is_ctr: string => bool;
/* A tuple or projection label written without quotes. Module-qualified
   names lex as projections and keywords as keywords, so either needs the
   quotes (#2512). */
let is_label_name: string => bool;
let quote_label_when_necessary: string => string;
let base_typs: list(string);
let is_base_typ: string => bool;
let is_typ_var: string => bool;
let listlit_lbl: list(string);
let empty_list: string;
let is_empty_list: string => bool;
let tuple_lbl: list(string);
let empty_tuple: string;
let is_empty_tuple: string => bool;
let mod_lbl: list(string);
let empty_module: string;
let is_empty_module: string => bool;
let is_opening_bracket: t => bool;
let is_closing_bracket: t => bool;
let label_of_opening_bracket: t => option(list(t));
let const_mono_delims: list(string);
let bad_token_cls: string => bad_token_cls;
let explicit_hole: string;
let ellipsis: string;
let is_explicit_hole: string => bool;
let implicit_hole_marker: string;
let is_implicit_hole_marker: string => bool;
let concave_hole_marker: string;
let is_concave_hole_marker: string => bool;
let is_llm_hole: string => bool;
let of_projector_invoke: t => option(t);
let split_invoke_opt: t => (t, option(t));
let of_projector_invoke_base: t => option(t);
let is_projector_invoke: t => bool;
let mk_projector_invoke: ProjectorKind.t => string;
let probe_start: string;
let probe_end: string;
