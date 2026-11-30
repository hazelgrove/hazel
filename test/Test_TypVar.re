open Alcotest;
open Language;

let name = (x: option(TypVar.t)): option(string) =>
  Option.map(x, ~f=TypVar.to_string);

let of_string_tests = [
  test_case("of_string accepts a variable name", `Quick, () =>
    check(option(string), "a", Some("a"), name(TypVar.of_string("a")))
  ),
  test_case("of_string accepts a capitalized name", `Quick, () =>
    check(option(string), "T", Some("T"), name(TypVar.of_string("T")))
  ),
  test_case("of_string rejects a primed capitalized name", `Quick, () =>
    check(option(string), "T'", None, name(TypVar.of_string("T'")))
  ),
  test_case("of_string rejects an operator", `Quick, () =>
    check(option(string), "+", None, name(TypVar.of_string("+")))
  ),
  test_case("of_constructor keeps the constructor's name", `Quick, () =>
    check(
      string,
      "Some",
      "Some",
      TypVar.to_string(
        TypVar.of_constructor(Constructor.of_literal("Some")),
      ),
    )
  ),
  test_case(
    "t_of_sexp rejects a name that is not a type variable's", `Quick, () =>
    check(
      bool,
      "raises",
      true,
      switch (TypVar.t_of_sexp(Sexplib.Sexp.Atom("+"))) {
      | _ => false
      | exception _ => true
      },
    )
  ),
];

/* numbered is total on the private type: what it makes reads back. */
let numbered_property =
  QCheck.Test.make(
    ~name="numbered keeps a type variable's name a type variable's name",
    ~count=200,
    QCheck.(
      pair(oneofl(["a", "x1", "T", "Foo_bar", "$Meta", "α"]), small_nat)
    ),
    ((base, n)) =>
    Option.is_some(
      TypVar.of_string(
        TypVar.to_string(TypVar.numbered(TypVar.of_literal(base), n)),
      ),
    )
  );

let tests = (
  "TypVar",
  of_string_tests @ [QCheck_alcotest.to_alcotest(numbered_property)],
);
