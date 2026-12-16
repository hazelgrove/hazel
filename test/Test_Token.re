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
    label_quoting("theorem", "`theorem`"),
    label_quoting("forall", "`forall`"),
    label_quoting("end", "`end`"),
    /* a form word still molds as a label where its form does not apply */
    test_case("a form word is still a label name", `Quick, () =>
      check(Alcotest.bool, "val", true, Token.is_label_name("val"))
    ),
    test_case(
      "every word a form delimits with is quoted as a label", `Quick, () =>
      check(
        list(string),
        "form delimiters that would print as bare labels",
        [],
        List.filter(FormId.delims, ~f=t =>
          Token.is_wordish(t)
          && String.equal(Token.quote_label_when_necessary(t), t)
        ),
      )
    ),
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
