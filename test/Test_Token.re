open Alcotest;
open Language;

let label_quoting = (written, expected) =>
  test_case(
    Printf.sprintf("label %s prints as %s", written, expected), `Quick, () =>
    check(
      string,
      written,
      expected,
      Token.quote_label_when_necessary(written),
    )
  );

let tests = (
  "Token",
  [
    label_quoting("a", "a"),
    label_quoting("Foo", "Foo"),
    label_quoting("Foo.bar", "`Foo.bar`"),
    label_quoting("in", "`in`"),
    label_quoting("a b", "`a b`"),
    test_case("keywords and qualified names are not label names", `Quick, () =>
      check(
        list(bool),
        "is_label_name",
        [false, false, true],
        List.map(~f=Token.is_label_name, ["in", "Foo.bar", "bar"]),
      )
    ),
  ],
);
