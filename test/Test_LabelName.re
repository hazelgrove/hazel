open Alcotest;
open Language;

let name = (l: option(LabelName.t)): option(string) =>
  Option.map(l, ~f=LabelName.to_string);

let tests = (
  "LabelName",
  [
    test_case("of_string accepts text with spaces", `Quick, () =>
      check(
        option(string),
        "a b",
        Some("a b"),
        name(LabelName.of_string("a b")),
      )
    ),
    test_case("of_string rejects a backtick", `Quick, () =>
      check(option(string), "a`b", None, name(LabelName.of_string("a`b")))
    ),
    test_case("of_string rejects a line break", `Quick, () =>
      check(
        option(string),
        "a\nb",
        None,
        name(LabelName.of_string("a\nb")),
      )
    ),
    test_case("of_token strips a quoted label's backticks", `Quick, () =>
      check(
        option(string),
        "`a b`",
        Some("a b"),
        name(LabelName.of_token("`a b`")),
      )
    ),
    test_case("of_token takes a name as it is", `Quick, () =>
      check(option(string), "x", Some("x"), name(LabelName.of_token("x")))
    ),
    test_case("sanitize drops backticks and line breaks", `Quick, () =>
      check(
        string,
        "a`b\nc",
        "abc",
        LabelName.to_string(LabelName.sanitize("a`b\nc")),
      )
    ),
  ],
);
