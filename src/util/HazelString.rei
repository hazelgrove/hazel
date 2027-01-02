/* Grapheme-indexed string operations, backing Hazel's string builtins.

   Hazel indexes strings by grapheme cluster, the unit the editor caret
   moves in and the unit a reader counts, so that

     string_sub(s, string_search(re, s, 0), n)

   composes. Patterns are JS regexes compiled with the `u` flag: they see
   code points, not bytes, though `.` still matches one code point of a
   multi-code-point cluster. */

let graphemes: string => array(string);
let length: string => int;
/* UTF-16 code units, as JS counts them. */
let utf16_length: string => int;
/* Index of the grapheme containing UTF-16 offset [u]; the grapheme count if
   [u] is at or past the end. Offsets that land inside a cluster report the
   cluster they fall in rather than the next one. */
let grapheme_of_utf16: (string, int) => int;
/* UTF-16 offset where grapheme [g] starts; clamped into range. */
let utf16_of_grapheme: (string, int) => int;
/* `len` graphemes from grapheme `idx`; None when the range falls outside the
   string. Never splits a cluster. */
let sub: (string, int, int) => option(string);

/* Full Unicode case mapping (`é`, `Σ`, `и`; `ß` becomes `SS`). */
let uppercase: string => string;
let lowercase: string => string;
let capitalize: string => string;
let uncapitalize: string => string;
/* JS trim: ASCII whitespace, Unicode Zs, the line and paragraph separators
   and the BOM. */
let trim: string => string;
/* Like String.escaped, but bytes >= 0x80 pass through untouched, so
   Scanf.unescaped still inverts it. */
let escaped: string => string;

/* matches, replace and search give None for a malformed pattern. */
/* Does `pattern` match anywhere in the string? */
let matches: (string, string) => option(bool);
/* `replace(pattern, s, by)` replaces every match; `by` is literal. */
let replace: (string, string, string) => option(string);
/* `split(sep, s)` splits on a literal separator; an empty one splits into
   graphemes. */
let split: (string, string) => list(string);
/* `search(pattern, s, start)`: the grapheme index of the first match at or
   after grapheme `start`, or -1. */
let search: (string, string, int) => option(int);
