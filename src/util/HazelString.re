[@coverage exclude_file];
open Js_of_ocaml;
open OptUtil.Syntax;

/* Grapheme-indexed string operations, backing Hazel's string builtins.

   Hazel indexes strings by grapheme cluster: that is the unit the editor
   caret moves in (`Inner(n)`) and the unit a user counts when looking at the
   text. The builtins therefore all agree on it, so that the natural idiom

     string_sub(s, string_search(re, s, 0), n)

   composes. The helpers below translate between graphemes and the two units
   the platform actually offers: UTF-16 code units (what JS strings and
   RegExp report) and UTF-8 bytes (what OCaml's String uses).

   Regex support here is code-point-correct, not grapheme-correct. Patterns
   compile with the `u` flag so `.`, character classes and `\p{...}` see whole
   code points instead of bytes, but `.` still matches one code point of a
   multi-code-point cluster (e.g. one member of a ZWJ emoji sequence). Match
   offsets are converted back to graphemes at the boundary. */

let graphemes = Unicode.to_array;

/* Not String.concat_array: Base v0.18's JS stub for it blits each string
   with caml_blit_bytes, which throws on js_of_ocaml's JS-string strings. */
let concat_array = (a: array(string)): string =>
  String.concat(Array.to_list(a));

let length = Unicode.length;

/* UTF-16 code units, as JS counts them. */
let utf16_length = (s: string): int => Js.string(s)##.length;

/* Index of the grapheme containing UTF-16 offset [u]; the grapheme count if
   [u] is at or past the end. Offsets that land inside a cluster report the
   cluster they fall in rather than the next one. */
let grapheme_of_utf16 = (s: string, u: int): int => {
  let clusters = graphemes(s);
  let n = Array.length(clusters);
  let rec go = (i: int, acc: int): int =>
    if (i >= n) {
      n;
    } else {
      let next = acc + utf16_length(clusters[i]);
      next > u ? i : go(i + 1, next);
    };
  u <= 0 ? 0 : go(0, 0);
};

/* UTF-16 offset where grapheme [g] starts; clamped into range. */
let utf16_offset = (clusters, g: int): int => {
  let n = Array.length(clusters);
  let g = g < 0 ? 0 : g > n ? n : g;
  let acc = ref(0);
  for (i in 0 to g - 1) {
    acc := acc^ + utf16_length(clusters[i]);
  };
  acc^;
};

let utf16_of_grapheme = (s, g) => utf16_offset(graphemes(s), g);

/* [len] graphemes starting at grapheme [idx]. None when the range falls
   outside the string, mirroring String.sub's Invalid_argument. Never splits a
   cluster, so the result is always well-formed. */
let sub = (s: string, idx: int, len: int): option(string) => {
  let clusters = graphemes(s);
  let n = Array.length(clusters);
  if (idx < 0 || len < 0 || idx > n || len > n - idx) {
    None;
  } else {
    Some(concat_array(Array.sub(clusters, ~pos=idx, ~len)));
  };
};

/* Full Unicode case mapping (so `é`/`Σ`/`и` are covered, and `ß` expands to
   `SS`), not OCaml's ASCII-only mapping. */
let uppercase = (s: string): string =>
  Js.to_string(Js.string(s)##toUpperCase);

let lowercase = (s: string): string =>
  Js.to_string(Js.string(s)##toLowerCase);

let map_first_grapheme = (f: string => string, s: string): string => {
  let clusters = graphemes(s);
  let n = Array.length(clusters);
  n == 0
    ? s
    : f(clusters[0])
      ++ concat_array(Array.sub(clusters, ~pos=1, ~len=n - 1));
};

let capitalize = map_first_grapheme(uppercase);
let uncapitalize = map_first_grapheme(lowercase);

/* JS trim: ASCII whitespace plus Unicode Zs, the line/paragraph separators
   and the BOM. A superset of OCaml's String.trim. */
let trim = (s: string): string => Js.to_string(Js.string(s)##trim);

/* Like String.escaped, except bytes >= 0x80 pass through untouched instead of
   becoming `\240\159\152\128`. Scanf.unescaped still inverts this exactly:
   it copies non-backslash bytes through unchanged. */
let escaped = (s: string): string => {
  let buf = Buffer.create(String.length(s));
  String.iter(s, ~f=c =>
    switch (c) {
    | '\\' => Buffer.add_string(buf, "\\\\")
    | '"' => Buffer.add_string(buf, "\\\"")
    | '\n' => Buffer.add_string(buf, "\\n")
    | '\t' => Buffer.add_string(buf, "\\t")
    | '\r' => Buffer.add_string(buf, "\\r")
    | '\b' => Buffer.add_string(buf, "\\b")
    | c when Char.to_int(c) < 0x20 || Char.to_int(c) == 0x7F =>
      Buffer.add_string(buf, sprintf("\\%03d", Char.to_int(c)))
    | c => Buffer.add_char(buf, c)
    }
  );
  Buffer.contents(buf);
};

let compile = StringUtil.unicode_regexp(~global=true);

/* Only a user-supplied pattern can be ill-formed. The separator of
   split is literal, so we can always compile its quoted form. */
let pattern = s =>
  try(Some(compile(s))) {
  | Js.Js_error.Exn(e) when String.equal(Js.Js_error.name(e), "SyntaxError") =>
    None
  };

/* Escape the regex metacharacters so a literal string matches itself. Every
   character escaped here is a legal identity escape under the `u` flag, and
   none of them can occur as a UTF-8 continuation byte. */
let quote = (s: string): string => {
  let buf = Buffer.create(String.length(s));
  String.iter(
    s,
    ~f=c => {
      switch (c) {
      | '^'
      | '$'
      | '\\'
      | '.'
      | '*'
      | '+'
      | '?'
      | '('
      | ')'
      | '['
      | ']'
      | '{'
      | '}'
      | '|'
      | '/' => Buffer.add_char(buf, '\\')
      | _ => ()
      };
      Buffer.add_char(buf, c);
    },
  );
  Buffer.contents(buf);
};

/* Does [pattern] match anywhere in [s]? */
let matches = (src: string, s: string): option(bool) => {
  let+ re = pattern(src);
  re##.lastIndex := 0;
  Js.to_bool(re##test(Js.string(s)));
};

/* Replace every match of [pattern]. [by] is literal: `$` in it is escaped so
   JS's `$1`/`$&` substitutions don't leak into Hazel. */
let replace = (src: string, s: string, by: string): option(string) => {
  let+ re = pattern(src);
  let by = String.concat(~sep="$$", String.split(by, ~on='$'));
  Js.to_string(Js.string(s)##replace(re, Js.string(by)));
};

/* Split on a literal separator. An empty separator splits into graphemes,
   which keeps clusters intact where JS would split code units. */
let split = (sep: string, s: string): list(string) =>
  if (String.equal(sep, "")) {
    Unicode.to_list(s);
  } else {
    Js.string(s)##split_regExp(compile(quote(sep)))
    |> Js.str_array
    |> Js.to_array
    |> Array.to_list
    |> List.map(~f=Js.to_string);
  };

/* Grapheme index of the first match at or after grapheme [start]; -1 if none. */
let search = (src: string, s: string, start: int): option(int) => {
  let+ re = pattern(src);
  let clusters = graphemes(s);
  /* Clamping past the end would allow an empty match before start. */
  if (start > Array.length(clusters)) {
    (-1);
  } else {
    re##.lastIndex := utf16_offset(clusters, start);
    switch (Js.Opt.to_option(re##exec(Js.string(s)))) {
    | None => (-1)
    | Some(handle) => grapheme_of_utf16(s, Js.match_result(handle)##.index)
    };
  };
};
