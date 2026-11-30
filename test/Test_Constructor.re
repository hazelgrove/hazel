open Alcotest;
open Language;

let name = (c: option(Constructor.t)): option(string) =>
  Option.map(c, ~f=Constructor.to_string);

let of_string_tests = [
  test_case("of_string accepts a capitalized name", `Quick, () =>
    check(
      option(string),
      "Some",
      Some("Some"),
      name(Constructor.of_string("Some")),
    )
  ),
  test_case("of_string rejects a variable name", `Quick, () =>
    check(option(string), "x", None, name(Constructor.of_string("x")))
  ),
  test_case("of_string rejects a primed name", `Quick, () =>
    check(option(string), "T'", None, name(Constructor.of_string("T'")))
  ),
  test_case("of_string rejects a filter meta-variable", `Quick, () =>
    check(option(string), "$v", None, name(Constructor.of_string("$v")))
  ),
  test_case("of_string rejects the empty string", `Quick, () =>
    check(option(string), "empty", None, name(Constructor.of_string("")))
  ),
];

let decoding_tests = [
  test_case("t_of_sexp reads a constructor name back", `Quick, () =>
    check(
      string,
      "round trip",
      "Cons",
      Constructor.to_string(
        Constructor.t_of_sexp(
          Constructor.sexp_of_t(Constructor.of_literal("Cons")),
        ),
      ),
    )
  ),
  test_case("t_of_sexp rejects a name that is not a constructor", `Quick, () =>
    check(
      bool,
      "raises",
      true,
      switch (Constructor.t_of_sexp(Sexplib.Sexp.Atom("lower"))) {
      | _ => false
      | exception _ => true
      },
    )
  ),
  test_case("t_of_yojson rejects a name that is not a constructor", `Quick, () =>
    check(
      bool,
      "raises",
      true,
      switch (Constructor.t_of_yojson(`String("lower"))) {
      | _ => false
      | exception _ => true
      },
    )
  ),
  test_case(
    "of_literal raises on a name that is not a constructor", `Quick, () =>
    check(
      bool,
      "raises",
      true,
      switch (Constructor.of_literal("lower")) {
      | _ => false
      | exception _ => true
      },
    )
  ),
];

let tests = ("Constructor", of_string_tests @ decoding_tests);
