open Util;

// make an enum
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t = string;

[@deriving (show({ with_path: false }), sexp, yojson)]
type bad_token_cls =
  | Other
  | BadInt;

let compare = String.compare;
let equal = String.equal;
let concat = (sep, xs) => String.concat(~sep, xs);
let starts_with = (~prefix, s) => String.is_prefix(s, ~prefix);
let split_on_char = (on, s) => String.split(s, ~on);
let sort_uniq = xs => List.dedup_and_sort(xs, ~compare);
let match = StringUtil.match;
let regexp = StringUtil.regexp;
let unicode_match = StringUtil.unicode_match;
let unicode_regexp = StringUtil.unicode_regexp;
let prefixes = StringUtil.prefixes;
let abbreviate = StringUtil.abbreviate;

let length = Unicode.length;
let append = Unicode.append;
let rm_nth = Unicode.remove_nth;
let rm_last = Unicode.remove_last;
let rm_first = Unicode.remove_first;
let rm_edge = (d: Direction.t, t) =>
  switch (d) {
  | Left => rm_last(t)
  | Right => rm_first(t)
  };
let split_nth = Unicode.split_nth;
let insert_nth = (idx, s, t) => Unicode.insert_nth(t, idx, s);
let to_list = Unicode.to_list;
let of_list = Unicode.of_list;

/* Token Recognition Predicates */

/* A. Secondary Notation (Comments, Whitespace, etc.)  */
let empty = ""; /* This is invalid for view */
let space = " ";
let linebreak = "\n";
let comment_regexp = regexp("^#[^#]*#$");
/* JS regex `$` also matches before a final newline. Do not absorb the
   newline typed AFTER a closed comment into that comment. */
let is_comment = t =>
  String.is_suffix(~suffix="#", t)
  && match(comment_regexp, t)
  || String.equal(t, "#");
let is_comment_delim = t => String.equal(t, "#");
let is_secondary = t =>
  List.mem([space, linebreak], t, ~equal) || is_comment(t);

/* STRINGS: special-case syntax */

/* is_string: last clause is a somewhat hacky way of making sure
   there are at most two quotes, in order to prevent merges */
let string_regexp = regexp("^\"[^\n]*\"$"); /* Multiline strings not supported */
let is_string = t =>
  match(string_regexp, t) && List.length(split_on_char('"', t)) < 4;
let string_delim = "\"";
let empty_string = append(string_delim, string_delim);
let is_string_delim = y => String.equal(string_delim, y);
/* Byte-based, which is exactly right here: every delimiter we quote with is
   a one-byte ASCII character, so the bytes stripped are the delimiters
   whatever the quoted content is. */
let strip_quotes = (~quote="\"", s) =>
  if (String.length(s) < 2) {
    s;
  } else if (!String.equal(String.sub(s, ~pos=0, ~len=1), quote)
             || !
                  String.equal(
                    String.sub(s, ~pos=String.length(s) - 1, ~len=1),
                    quote,
                  )) {
    s;
  } else {
    String.sub(s, ~pos=1, ~len=String.length(s) - 2);
  };

let string_quote = s => "\"" ++ s ++ "\"";

/* Grapheme width: functions taking into account that some unicode
   clusters (emoji, CJK, fullwidth forms) occupy two grid columns.
   These apply to EVERY token; Unicode.Width short-circuits on ASCII, so
   the common case costs a byte scan. */

let column_to_grapheme_index = Unicode.Width.column_to_grapheme_index;

/* Measured columns occupied by the first `count` graphemes of the token. */
let prefix_columns = (t: t, count: int): int =>
  Unicode.Width.columns_through_prefix(t, count);

let columns = Unicode.Width.columns_of_string;

let bounding_box = (t: t): Point.t => {
  let (row, col) = Unicode.Width.bounding_box_for(t);
  Point.mk(~row, ~col);
};

let quoted_label_regexp = regexp("^`[^`\n]*`$");
let is_quoted_label = t => match(quoted_label_regexp, t);
let label_delim = "`";
let is_quoted_label_delim = y => String.equal(label_delim, y);
let label_quote = s => label_delim ++ s ++ label_delim;

let closing_stringlit_or_comment = (char, t: t): bool =>
  is_string(t)
  && is_string_delim(char)
  || is_comment(t)
  && is_comment_delim(char)
  || is_quoted_label(t)
  && is_quoted_label_delim(char);

let is_string_or_comment = t =>
  is_string(t) || is_comment(t) || is_quoted_label(t);
let is_string_or_comment_delim = t =>
  is_string_delim(t) || is_comment_delim(t) || is_quoted_label_delim(t);

/* Number of leading ASCII spaces in one line of a token's text. */
let leading_spaces = (line: string): int => {
  let n = ref(0);
  while (n^ < String.length(line) && Char.equal(line.[n^], ' ')) {
    incr(n);
  };
  n^;
};

/* Re-indent the continuation rows (every line after the first) of a
   multiline comment: f(i, line) is line i's new count of leading spaces. */
let map_continuation_indents =
    (~f: (int, string) => int, text: string): string =>
  switch (String.split(text, ~on='\n')) {
  | [] => text
  | [first, ...rest] =>
    let rest =
      List.mapi(
        rest,
        ~f=(i, line) => {
          let n = leading_spaces(line);
          let k = max(0, f(i + 1, line));
          k == n
            ? line
            : String.make(k, ' ')
              ++ String.sub(line, ~pos=n, ~len=String.length(line) - n);
        },
      );
    String.concat(~sep="\n", [first, ...rest]);
  };

/* Continuation rows sit at absolute columns, so when a comment's opening
   `#` moves by delta they move with it, stopping at column 0. Blank rows
   are not padded. */
let shift_continuation_rows = (delta: int, text: string): string =>
  delta == 0
    ? text
    : map_continuation_indents(
        text,
        ~f=(_, line) => {
          let n = leading_spaces(line);
          n == String.length(line) && delta > 0 ? n : n + delta;
        },
      );

/* Where grapheme offset k of `before` lands in `after`, when the two
   differ only in the leading spaces of their lines. */
let realign_offset = (~before: string, ~after: string, k: int): int => {
  let rec go = (acc, k, bs, rest) =>
    switch (bs, rest) {
    | ([b, ...bs], [a, ...rest])
        when k > length(b) && !List.is_empty(rest) =>
      go(acc + length(a) + 1, k - length(b) - 1, bs, rest)
    | ([b, ..._], [a, ..._]) =>
      let (nb, na) = (leading_spaces(b), leading_spaces(a));
      acc + (k >= nb ? k - nb + na : min(k, na));
    | _ => acc + k
    };
  go(0, k, String.split(before, ~on='\n'), String.split(after, ~on='\n'));
};

/* Source indentation is recomputed for code, but leading whitespace inside
   a comment is content: a continuation row loses only as much as the row
   its comment opened on, so it keeps its place relative to the `#`. Scan
   ASCII delimiters without changing UTF-8 bytes; hashes in strings or
   quoted labels must not open comments. */
let trim_leading_code_whitespace = (s: string): string => {
  let s = StringUtil.unix_linebreaks(s);
  let result = Buffer.create(String.length(s));
  let quote = ref(None);
  let escaped = ref(false);
  let line_start = ref(true);
  /* columns dropped from the current line, and from the line the open
     comment started on */
  let line_cut = ref(0);
  let comment_cut = ref(0);
  String.iter(
    ~f=
      c =>
        if (Char.equal(c, '\n')) {
          Buffer.add_char(result, c);
          line_start := true;
          line_cut := 0;
          if (!Option.equal(Char.equal, quote^, Some('#'))) {
            quote := None;
          };
          escaped := false;
        } else if (line_start^
                   && (Char.equal(c, ' ') || Char.equal(c, '\t'))
                   && (
                     switch (quote^) {
                     | None => true
                     | Some('#') => line_cut^ < comment_cut^
                     | Some(_) => false
                     }
                   )) {
          incr(line_cut);
        } else {
          Buffer.add_char(result, c);
          line_start := false;
          switch (quote^) {
          | Some('#') =>
            if (Char.equal(c, '#')) {
              quote := None;
            }
          | Some(q) =>
            if (escaped^) {
              escaped := false;
            } else if (Char.equal(c, '\\')) {
              escaped := true;
            } else if (Char.equal(c, q)) {
              quote := None;
            }
          | None =>
            if (Char.equal(c, '#')
                || Char.equal(c, '"')
                || Char.equal(c, '`')) {
              quote := Some(c);
              comment_cut := line_cut^;
            }
          };
        },
    s,
  );
  Buffer.contents(result);
};

let true_ = "true";
let false_ = "false";
let bools = [true_, false_];
let is_bool = match(regexp("^(" ++ concat("|", bools) ++ ")$"));
let undefined = "undefined";
let is_undefined = match(regexp("^" ++ undefined ++ "$"));
let wild = "_";
let is_wild = match(regexp("^" ++ wild ++ "$"));

let keywords = [
  "fun",
  "let",
  "in",
  "type",
  "case",
  "test",
  "if",
  "then",
  "else",
  "hint",
  "module",
  /* The words that open a form and may be followed by a parenthesis
     (`typfun (a, b) -> …`): listing them keeps the space before the `(` */
  "fix",
  "typfun",
  "forall",
  "hide",
  "eval",
  "pause",
  "debug",
  "use",
];

/* Keywords reserved only in type position: valid as variables and record
   labels in expressions/patterns, so kept out of the global [keywords] list. */
let typ_keywords = ["poly", "abs", "rec"];

let is_keyword = match(regexp("^(" ++ concat("|", keywords) ++ ")$"));
let is_typ_keyword =
  match(regexp("^(" ++ concat("|", typ_keywords) ++ ")$"));

let is_keyword_for_sort = (sort: Sort.t, t: t): bool =>
  is_keyword(t)
  || (
    switch (sort) {
    | Typ
    | Drv(Typ) => is_typ_keyword(t)
    | Any
    | Pat
    | TPat
    | Rul
    | Exp
    | Mod
    | Sig
    | MPat
    | Label
    | Drv(Jdmt | Ctx | Prop | Exp | Pat | TPat) => false
    }
  );

/* ASCII identifier-ish character classes (byte-based; a non-ASCII
 * leading byte counts as non-wordish) */
let is_wordish_char = (c: char): bool =>
  switch (c) {
  | 'a' .. 'z'
  | 'A' .. 'Z'
  | '0' .. '9'
  | '_' => true
  | _ => false
  };

/* Nonempty and BEGINS wordish (first byte only) */
let is_wordish = (t: t): bool => length(t) > 0 && is_wordish_char(t.[0]);

/* Nonempty with NO wordish bytes anywhere */
let is_symbolic = (t: t): bool => {
  let n = String.length(t);
  let rec go = k => k >= n || !is_wordish_char(t.[k]) && go(k + 1);
  n > 0 && go(0);
};

/* Potential tokens: These are fallthrough classes which determine
 * the behavior when inserting a character in contact with a token */

/* Operators are a closed list; names are everything left over. That keeps
 * the two disjoint by construction (mold resolution needs it) and makes a
 * new Unicode character default to being a name.
 *
 * The ASCII 18 are a pin: exactly the operator characters from before names
 * took Unicode. A character earns a place in the Unicode half by appearing
 * in operator POSITION, not by being printed -- these five are the Drv
 * judgment symbols ExpToSegment emits as infix tiles. */
let ascii_operator_chars = {|!%&*+,\-./:;<=>@\\|~|};
let unicode_operator_chars = {|∈≠≮≯⊆|};
let operator_chars = ascii_operator_chars ++ unicode_operator_chars;

/* Neither class: delimiters, whitespace, control characters, and the
 * two hole markers, `¿` (operand hole) and `⧖` (operator hole). They are
 * excluded so a decoded slide like `[1, ¿, 3]` doesn't merge `¿,` into
 * one token, and `x⧖y` stays three; see Haz3lcore.MarkerParse. */
let excluded_chars = {|"`#¿⧖\s\x00-\x1F\x7F\[\]\(\)\{\}|};

/* Names are the complement, so `é 日 😀 © ✓ λ` all behave alike and a
 * decomposed `é` stays one name. On ASCII this is exactly `a-zA-Z0-9_'?^$`
 * as before; the var/ctr regexps below drop all but `_` and `'`. */
let non_name_chars = operator_chars ++ excluded_chars;

/* UTF-8-aware rather than StringUtil.match: Js_of_ocaml.Regexp is
 * byte-oriented, so `¿` in a class excludes its two bytes independently --
 * rejecting `¢ £ ± ¬` and anything ending 0xBF -- and `\s` rejects anything
 * containing byte 0xA0. */
/* A name, or a number with a `.` in it. The number starts with a digit, as
 * Menhir's does: `_.a` is a projection from `_`, not one token. */
let is_potential_operand =
  unicode_match(
    unicode_regexp(
      "^([^"
      ++ non_name_chars
      ++ "]+)$|^([0-9][0-9_]*\\.(?:[^"
      ++ non_name_chars
      ++ {|\^\$]|\.)*)$|},
    ),
  );

let is_potential_operator =
  /* Multiline operators not supported */
  unicode_match(unicode_regexp("^[" ++ operator_chars ++ "]+$"));

/* `^` leads the livelit and projector-invocation prefixes, so a token
 * starting with it wants the same spacing an operator gets. */
let begins_with_potential_operator =
  unicode_match(unicode_regexp("^[" ++ operator_chars ++ {|\^]+|}));

let is_potential_token = t =>
  if (String.is_prefix(t, ~prefix=">")) {
    /* This case is necessary due to the ambiguity between operators
     * beginning with `>` and `>` as closing delimiter for type ap;.
     * e.g. `map@<a>==1 has an ambiguous lex otherwise*/
    String.equal(t, ">")
    || String.equal(t, ">=")
    || String.equal(t, ">.")
    || String.equal(t, ">=.");
  } else {
    String.equal(t, "()")
    || String.equal(t, "[]")
    || String.equal(t, "{}")
    || String.equal(t, "¿")  /* implicit-hole marker; see Haz3lcore.MarkerParse */
    || String.equal(t, "⧖")  /* operator-hole marker; see concave_hole_marker */
    || is_potential_operand(t)
    || is_potential_operator(t)
    || is_string(t)
    || is_comment(t)
    || is_quoted_label(t);
  };

let int_regexp = regexp("^-?\\d+[0-9_]*$");
let is_float = match(regexp("^-?[0-9]*\\.?[0-9]*((e|E)-?[0-9]*)?$"));
let is_arbitary_float = x =>
  !String.equal(x, ".") && !String.equal(x, "-") && is_float(x);
let is_int = str =>
  match(int_regexp, str) && Option.is_some(Bigint.of_string_opt(str));
/* NOTE: The is_arbitary_int check is necessary to prevent
   minuses from being parsed as part of the int token. */

let is_bad_int = str => match(int_regexp, str) && !is_int(str);

/* NOTE: As well as making is_float  disjoint from is_int,
   the is_arbitary_int  also prevents ints over int_max from being
   cast as floats. The is_arbitary_float check is necessary to prevent
   minuses from being parsed as part of the float token. */
let is_float = str =>
  !match(int_regexp, str)
  && is_arbitary_float(str)
  && Option.is_some(float_of_string_opt(str));

/* CASE. Hazel tells constructors from variables by capitalization, but most
 * of Unicode has no case at all. Caseless characters count as NON-uppercase,
 * so `日本語` and `😀foo` are variables while `Café` and `Foo😀` are
 * constructors (the rule Swift and Julia use). Titlecase letters (`ǅ`) count
 * as uppercase. */
let uppercase_chars = {|\p{Lu}\p{Lt}|};

/* What may continue a name: every name character except the ASCII
 * modifier-ish ones, which only ever prefix or suffix a token. `'` is
 * allowed in vars and capitalized names but may not start a name. What
 * may START a name additionally excludes digits, so `1abc` is not a name. */
let name_start_class = "[^" ++ non_name_chars ++ {|0-9'?\^\$]|};
let name_rest_class = "[^" ++ non_name_chars ++ {|'?\^\$]|};
let var_rest_class = "[^" ++ non_name_chars ++ {|?\^\$]|};

let lowercase_start = "(?![" ++ uppercase_chars ++ "])" ++ name_start_class;
let uppercase_start = "[" ++ uppercase_chars ++ "]";

let is_livelit =
  unicode_match(
    unicode_regexp("^\\^" ++ lowercase_start ++ name_rest_class ++ "*$"),
  );

let parse_livelit = (str): string =>
  if (length(str) > 1 && starts_with(~prefix="^", str)) {
    rm_first(str);
  } else {
    "invalid form";
  };

/* Plain name or `$`-prefixed name (either case) */
let unqualified_var_pattern =
  "(^"
  ++ lowercase_start
  ++ var_rest_class
  ++ "*$)|(^\\$"
  ++ name_start_class
  ++ var_rest_class
  ++ "*$)";
let qualified_var_pattern =
  "(^"
  ++ uppercase_start
  ++ var_rest_class
  ++ "*\\."
  ++ lowercase_start
  ++ var_rest_class
  ++ "*$)";
let var_regexp =
  unicode_regexp(unqualified_var_pattern ++ "|" ++ qualified_var_pattern);
let unqualified_var_regexp = unicode_regexp(unqualified_var_pattern);
let is_reserved_atom = str =>
  is_bool(str) || is_undefined(str) || is_livelit(str) || is_wild(str);
let is_var = str => !is_reserved_atom(str) && unicode_match(var_regexp, str);
let is_unqualified_var = str =>
  !is_reserved_atom(str) && unicode_match(unqualified_var_regexp, str);

/* Constructor / module / type names accept trailing primes (`Result'`). */
let capitalized_name_regexp =
  unicode_regexp("^" ++ uppercase_start ++ var_rest_class ++ "*$");
let is_ctr = unicode_match(capitalized_name_regexp);

/* The words a form uses as a delimiter that lex as their form where a
   label of an expression, a pattern or a type belongs, so a label named one
   prints quoted. Other form words, as val, read back as labels and print
   bare. A test keeps this in step with FormId.delims, which this module
   cannot see. */
let label_breaking_words = [
  "abs",
  "case",
  "debug",
  "else",
  "eval",
  "fix",
  "forall",
  "fun",
  "hide",
  "hint",
  "if",
  "in",
  "let",
  "module",
  "of_alfa_exp",
  "of_alfa_pat",
  "of_alfa_tpat",
  "of_alfa_typ",
  "of_ctx",
  "of_jdmt",
  "of_prop",
  "pause",
  "poly",
  "proof_object",
  "proof_of",
  "rec",
  "test",
  "then",
  "theorem",
  "type",
  "typfun",
  "use",
];

/* A tuple or projection label written without quotes. Module-qualified
   names lex as projections and keywords as keywords, so either needs the
   quotes (#2512). */
let is_label_name = t =>
  (is_unqualified_var(t) || is_ctr(t)) && !is_keyword(t);

let quote_label_when_necessary = (l: string): string =>
  is_label_name(l) && !List.mem(label_breaking_words, l, ~equal=String.equal)
    ? l : label_quote(l);

/* Atom type names recognized by MakeTerm as Atom(...) in Typ sort,
 * plus "Void" and the Drv* names recognized as DrvQuoteTy(sort).
 * Derived from BaseAtom.table, the single home for these spellings. */
let base_typs = BaseAtom.base_typs;
let is_base_typ = match(regexp("^(" ++ concat("|", base_typs) ++ ")$"));
let is_typ_var = str =>
  is_var(str) || unicode_match(capitalized_name_regexp, str);

/* List literals */
let list_start = "[";
let list_end = "]";
let listlit_lbl = [list_start, list_end];
let empty_list = append(list_start, list_end);
let is_empty_list = equal(empty_list);

/* Tuples */
let tuple_start = "(";
let tuple_end = ")";
let tuple_lbl = [tuple_start, tuple_end];
let empty_tuple = append(tuple_start, tuple_end);
let is_empty_tuple = equal(empty_tuple);

/* Modules */
let mod_start = "{";
let mod_end = "}";
let mod_lbl = [mod_start, mod_end];
let empty_module = append(mod_start, mod_end);
let is_empty_module = equal(empty_module);

/* Bracket pairs: the single home for the open/close/label
 * correspondence of the paired bracket delimiters */
let bracket_pairs: list((t, t, list(t))) = [
  (tuple_start, tuple_end, tuple_lbl),
  (list_start, list_end, listlit_lbl),
  (mod_start, mod_end, mod_lbl),
];

let is_opening_bracket = (t: t): bool =>
  List.exists(~f=((op, _, _)) => equal(op, t), bracket_pairs);

let is_closing_bracket = (t: t): bool =>
  List.exists(~f=((_, cl, _)) => equal(cl, t), bracket_pairs);

let label_of_opening_bracket = (t: t): option(list(t)) =>
  List.find(~f=((op, _, _)) => equal(op, t), bracket_pairs)
  |> Option.map(~f=((_, _, lbl)) => lbl);

let const_mono_delims =
  base_typs
  @ bools
  @ [undefined, wild, empty_list, empty_tuple, empty_module, empty_string];

let bad_token_cls: string => bad_token_cls = t =>
  switch () {
  | _ when is_bad_int(t) => BadInt
  | _ => Other
  };

/* Explicit hole syntax */

let explicit_hole = "?";
let llm_hole = "??";
let llm_advanced_reasoning_hole = "?a";
/* "…" is a hole alias: placeholder ellipses in illustration code
 * (ExplainThis forms, tutorial examples) are holes semantically */
let ellipsis = "\xe2\x80\xa6"; /* … */
let is_explicit_hole = t =>
  String.equal(t, explicit_hole) || String.equal(t, ellipsis);

/* Implicit-hole marker: the textual stand-in for a Grout piece used by
 * Haz3lcore.MarkerParse so decode|encode round-trips preserve Grout
 * positions. A single non-identifier, non-operator character that the
 * tokeniser treats as its own atomic token (won't glue with adjacent
 * commas, semicolons, or identifiers). */
let implicit_hole_marker = "¿";
let is_implicit_hole_marker = t => String.equal(t, implicit_hole_marker);

/* Concave-grout marker: `¿` stands in for CONVEX Grout (an operand
 * hole, grammatically expressible as `?`), but concave Grout is an
 * OPERATOR hole (`1 <grout> 2`) that no operand marker can spell --
 * printing both shapes as `¿` made persisted text ambiguous AND
 * unparseable by the fast path (`1 ¿ 2` lexes as three operands),
 * dropping every reload of such a document into the quadratic
 * recovering parser. Same atomic-token character requirements as the
 * ¿ marker above. */
let concave_hole_marker = "\xe2\xa7\x96"; /* ⧖ U+29D6 WHITE HOURGLASS */
let is_concave_hole_marker = t => String.equal(t, concave_hole_marker);
let is_llm_hole = t =>
  String.equal(t, llm_hole) || String.equal(t, llm_advanced_reasoning_hole);

/* Projector invocation textual syntax */
let projector_invoke_prefix = "^^";

/* Strip the `^^` prefix, yielding the invoke body — option suffix and all,
   unlike of_projector_invoke_base below. No validation; that is
   is_projector_invoke's job.
     "^^probe_table" ==> Some("probe_table")   (base gives Some("probe"))
     "^^p"           ==> Some("p")   (no such kind; still stripped)
     "let" / "^^"    ==> None */
let of_projector_invoke = (input: t): option(t) =>
  if (starts_with(~prefix=projector_invoke_prefix, input)
      && length(input) > 2) {
    Some(snd(split_nth(input, 2)));
  } else {
    None;
  };

/* A `_opt` suffix on the invoke body is a trigger OPTION (e.g. the
   probe renderer in `^^probe_table`) — stripped for validity; Triggers
   parses the option itself. `_` is safe: no kind name contains one,
   and it merges into a single editor token. Splits on the FIRST `_`;
   whatever follows is the option verbatim.
     "probe"       ==> ("probe", None)
     "probe_table" ==> ("probe", Some("table"))
     "probe_a_b"   ==> ("probe", Some("a_b")) */
let split_invoke_opt = (body: t): (t, option(t)) =>
  switch (String.lsplit2(body, ~on='_')) {
  | Some((base, opt)) => (base, Some(opt))
  | None => (body, None)
  };

/* The kind name a trigger token names, with any option stripped.
   "^^probe_table" ==> Some("probe")
   "^^probe"       ==> Some("probe")
   "let"           ==> None   (not a trigger at all) */
let of_projector_invoke_base = (input: t): option(t) =>
  Option.map(
    ~f=body => fst(split_invoke_opt(body)),
    of_projector_invoke(input),
  );

/* Does this token name a known projector kind? Checks the WHOLE body, so a
   trigger carrying an option fails here even though its base names a kind
   — Triggers.is_refractor_trigger is the option-aware counterpart, which
   is why Triggers.expand_projector tries the refractor arm first.
     "^^probe" / "^^slider" ==> true
     "^^probe_table"        ==> false  (no kind is named "probe_table")
     "^^p" / "let" / "^^"   ==> false */
let is_projector_invoke = (str: t): bool =>
  Option.exists(of_projector_invoke(str), ~f=ProjectorKind.is_name);

/* The trigger token naming a kind. Never carries an option suffix; callers
   that want one (Triggers.refractor_to_invoke) append `_opt` themselves.
     Probe ==> "^^probe" */
let mk_projector_invoke = (kind: ProjectorKind.t): string =>
  append(projector_invoke_prefix, ProjectorKind.name(kind));

/* Unicode probe brackets for CLI text output */
let probe_start = "⟦";
let probe_end = "⟧";

/* Whether two tokens side by side would read as one operator and what is left
   (`1 !: -2`, `1: -2`). `…` is no token of a program: Abbreviate writes it. */
let run_together = (s1, s2) =>
  is_potential_operator(s1)
  && begins_with_potential_operator(s2)
  && !String.is_prefix(s2, ~prefix="…");

/* Whether ExpToSegment's auto-formatting puts a space between adjacent
   tokens `s1` and `s2`; `left_sort` is the sort of the form `s1` opens.
   Shared with Abbreviate, which charges exactly these spaces. */
let should_add_space =
    (~left_sort: Sort.t=Sort.Exp, s1: string, s2: string): bool =>
  switch () {
  | _ when String.is_suffix(s1, ~suffix="(") => false
  | _ when String.is_suffix(s1, ~suffix="[") => false
  | _ when String.is_prefix(s2, ~prefix=")") => false
  | _ when String.is_prefix(s2, ~prefix="]") => false
  | _ when String.is_prefix(s2, ~prefix=",") => false
  | _ when String.is_prefix(s2, ~prefix=";") => false
  | _ when run_together(s1, s2) => true
  | _ when String.is_prefix(s2, ~prefix=":") => false
  | _ when String.equal(s1, ":") => false
  | _ when String.is_suffix(s1, ~suffix=" ") => false
  | _ when String.is_prefix(s2, ~prefix=" ") => false
  | _ when String.is_suffix(s1, ~suffix="\n") => false
  | _ when String.is_prefix(s2, ~prefix="\n") => false
  | _
      when
        String.is_suffix(s1, ~suffix="PROJECTOR")
        && String.is_prefix(s2, ~prefix="(") =>
    false
  | _
      when
        String.is_suffix(s1, ~suffix=")")
        && String.is_prefix(s2, ~prefix="(") =>
    false
  | _
      when
        is_potential_operand(s1)
        && !is_keyword_for_sort(left_sort, s1)
        && String.is_prefix(s2, ~prefix="(") =>
    false
  | _ when String.is_suffix(s1, ~suffix="…") =>
    /* Hack case for probe projector abbreviations */
    false
  | _
      when
        String.equal(s1, ".")
        && (is_quoted_label(s2) || is_var(s2) || is_ctr(s2)) =>
    false
  | _
      when
        String.equal(s2, ".")
        && (
          is_quoted_label(s1)
          || is_var(s1)
          || is_ctr(s1)
          || String.is_suffix(s1, ~suffix=")")
        ) =>
    false
  /* A space is the default for any other pair, since gluing two tokens can
     change how they lex. */
  | _ => true
  };
