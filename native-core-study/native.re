/* de-web-core 09dfba77cd, with strict end-of-input for JS $. */
let regexp = s => {
  let s = String.is_suffix(s, ~suffix="$") ? String.drop_suffix(s, 1) ++ "\\z" : s;
  Re.Pcre.re(s) |> Re.compile;
};
let match = (r, s) => Re.execp(r, s);
let replace = (r, s, by) => Re.replace_string(~all=true, r, ~by, s);
let unicode_regexp = (i, _) => List.nth_exn(Hand.patterns, i);
let unicode_match = (r, s) => Re.execp(r, Hand.project(s));
