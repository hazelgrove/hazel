open Language;
open Test_Statics_Proof;

let is_wildcard =
  fun
  | Mark.IsWildcard(_) => true
  | _ => false;

let is_free = name =>
  fun
  | Mark.Free(x) => String.equal(x, name)
  | _ => false;

let tests = (
  "Statics.Wildcard",
  [
    expects_mark("$e outside a filter is marked", "$e + 1", is_wildcard),
    expects_mark("$v outside a filter is marked", "$v", is_wildcard),
    expects_mark(
      "filter body rejects wildcards",
      "pause $e in $v",
      is_wildcard,
    ),
    expects_no_mark(
      "$e and $v in a filter pattern are not marked",
      "pause $e + $v in 1 + 2",
      is_wildcard,
    ),
    expects_mark(
      "$x in a filter pattern is a free variable",
      "pause $x in 1",
      is_free("$x"),
    ),
  ],
);
