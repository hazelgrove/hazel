open Util;

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t = string;

let equal = String.equal;

/* CASE. Hazel tells constructors from variables by capitalization, but most
 * of Unicode has no case at all. Caseless characters count as NON-uppercase,
 * so `日本語` and `😀foo` are variables while `Café` and `Foo😀` are
 * constructors (the rule Swift and Julia use). Titlecase letters (`ǅ`) count
 * as uppercase. Token builds its name regexps from this. */
let uppercase_chars = {|\p{Lu}\p{Lt}|};

let capitalized_regexp =
  StringUtil.unicode_regexp("^[" ++ uppercase_chars ++ "]");
let is_capitalized = StringUtil.unicode_match(capitalized_regexp);

/* A fresh variant of x, for renaming a binder away from capture. Prime it,
   as is conventional, unless x is capitalized (e.g. a module name): `'`
   can't appear in a capitalized name, so use `_` there instead (#2780). */
let next_name = (x: t) => x ++ (is_capitalized(x) ? "_" : "'");

let rec free_name = (x: t, bound: list(t)) =>
  if (List.mem(bound, x, ~equal)) {
    free_name(next_name(x), bound);
  } else {
    x;
  };
