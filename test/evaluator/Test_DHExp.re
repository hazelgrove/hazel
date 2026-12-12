/* Unit tests for the DHExp helpers the evaluator relies on:
   strip_ascriptions, assign_name_if_none, ty_subst, ty_comparable and
   poly_equal. Each is exercised on hand-built terms so the expected
   result follows directly from the function's documented contract. */
open Alcotest;
open Language;
open IdTagged.FreshGrammar;

let exp =
  testable(Fmt.using(DHExp.show, Fmt.string), Equality.syntactic.exp);
let pat =
  testable(Fmt.using(Language.Pat.show, Fmt.string), Equality.syntactic.pat);

let ty_a = () => Typ.var("a");
let tp_a = () => TPat.var("a");
let tp_b = () => TPat.var("b");

let strip_tests = [
  test_case(
    "strip_ascriptions removes expression ascriptions",
    `Quick,
    () => {
      check(
        exp,
        "outer",
        Exp.int(1),
        DHExp.strip_ascriptions(Exp.asc(Exp.int(1), Typ.int())),
      );
      check(
        exp,
        "nested",
        Exp.int(1),
        DHExp.strip_ascriptions(
          Exp.asc(Exp.asc(Exp.int(1), Typ.int()), Typ.int()),
        ),
      );
      check(
        exp,
        "under other forms",
        Exp.bin_op(Int(Plus), Exp.int(1), Exp.int(2)),
        DHExp.strip_ascriptions(
          Exp.bin_op(
            Int(Plus),
            Exp.asc(Exp.int(1), Typ.int()),
            Exp.int(2),
          ),
        ),
      );
    },
  ),
  test_case("strip_ascriptions removes pattern ascriptions", `Quick, () =>
    check(
      exp,
      "let (x : Int) = 1 in x",
      Exp.let_(Pat.var("x"), Exp.int(1), Exp.var("x")),
      DHExp.strip_ascriptions(
        Exp.let_(
          Pat.asc(Pat.var("x"), Typ.int()),
          Exp.int(1),
          Exp.var("x"),
        ),
      ),
    )
  ),
  test_case(
    "strip_ascriptions_pat strips nested pattern ascriptions", `Quick, () =>
    check(
      pat,
      "((x : Int), (y : Bool))",
      Pat.tuple([Pat.var("x"), Pat.var("y")]),
      DHExp.strip_ascriptions_pat(
        Pat.tuple([
          Pat.asc(Pat.var("x"), Typ.int()),
          Pat.asc(Pat.var("y"), Typ.bool()),
        ]),
      ),
    )
  ),
  test_case(
    "strip_ascriptions leaves ascription-free terms alone",
    `Quick,
    () => {
      let e = Exp.tuple([Exp.int(1), Exp.string("s")]);
      check(exp, "unchanged", e, DHExp.strip_ascriptions(e));
    },
  ),
];

let name_of = (e: DHExp.t): option(string) =>
  switch (DHExp.term_of(e)) {
  | Fun(_, _, _, name)
  | TypFun(_, _, name) => name
  | _ => None
  };

let assign_name_tests = [
  test_case("assign_name_if_none names an anonymous function", `Quick, () =>
    check(
      option(string),
      "named f",
      Some("f"),
      name_of(
        DHExp.assign_name_if_none(
          Exp.fn(Pat.var("x"), Exp.var("x"), None, None),
          Some("f"),
        ),
      ),
    )
  ),
  test_case("assign_name_if_none keeps an existing name", `Quick, () =>
    check(
      option(string),
      "still g",
      Some("g"),
      name_of(
        DHExp.assign_name_if_none(
          Exp.fn(Pat.var("x"), Exp.var("x"), None, Some("g")),
          Some("f"),
        ),
      ),
    )
  ),
  test_case("assign_name_if_none names a type function", `Quick, () =>
    check(
      option(string),
      "named f",
      Some("f"),
      name_of(
        DHExp.assign_name_if_none(
          Exp.typ_fun(tp_a(), Exp.int(1), None),
          Some("f"),
        ),
      ),
    )
  ),
  test_case("assign_name_if_none looks through an ascription", `Quick, () =>
    switch (
      DHExp.term_of(
        DHExp.assign_name_if_none(
          Exp.asc(
            Exp.fn(Pat.var("x"), Exp.var("x"), None, None),
            Typ.arrow(Typ.int(), Typ.int()),
          ),
          Some("f"),
        ),
      )
    ) {
    | Asc(f, _) => check(option(string), "named f", Some("f"), name_of(f))
    | _ => fail("expected an Asc")
    }
  ),
];

let ty_subst_tests = [
  test_case("ty_subst replaces the type variable in ascriptions", `Quick, () =>
    check(
      exp,
      "(1 : a)[Int/a]",
      Exp.asc(Exp.int(1), Typ.int()),
      DHExp.ty_subst(Typ.int(), tp_a(), Exp.asc(Exp.int(1), ty_a())),
    )
  ),
  test_case(
    "ty_subst replaces the type variable in type applications", `Quick, () =>
    check(
      exp,
      "(f @ <a>)[Int/a]",
      Exp.typ_ap(Exp.var("f"), Typ.int()),
      DHExp.ty_subst(Typ.int(), tp_a(), Exp.typ_ap(Exp.var("f"), ty_a())),
    )
  ),
  test_case(
    "ty_subst stops at a type function rebinding the variable",
    `Quick,
    () => {
      let e = Exp.typ_fun(tp_a(), Exp.asc(Exp.int(1), ty_a()), None);
      check(exp, "shadowed", e, DHExp.ty_subst(Typ.int(), tp_a(), e));
    },
  ),
  test_case(
    "ty_subst goes under a type function binding another variable", `Quick, () =>
    check(
      exp,
      "typfun b -> (1 : a)",
      Exp.typ_fun(tp_b(), Exp.asc(Exp.int(1), Typ.int()), None),
      DHExp.ty_subst(
        Typ.int(),
        tp_a(),
        Exp.typ_fun(tp_b(), Exp.asc(Exp.int(1), ty_a()), None),
      ),
    )
  ),
  test_case(
    "ty_subst with a non-variable type pattern is the identity",
    `Quick,
    () => {
      let e = Exp.asc(Exp.int(1), ty_a());
      check(
        bool,
        "returned as-is",
        true,
        phys_equal(e, DHExp.ty_subst(Typ.int(), TPat.empty_hole(), e)),
      );
    },
  ),
];

let comparable = (msg, expected, d1, d2) =>
  check(bool, msg, expected, DHExp.ty_comparable(d1, d2));

let ty_comparable_tests = [
  test_case(
    "ty_comparable: atoms compare only within a class",
    `Quick,
    () => {
      comparable("Int/Int", true, Exp.int(1), Exp.int(2));
      comparable("Bool/Bool", true, Exp.bool(true), Exp.bool(false));
      comparable("String/String", true, Exp.string("a"), Exp.string("b"));
      comparable("Float/Float", true, Exp.float(1.), Exp.float(2.));
      comparable("Int/Bool", false, Exp.int(1), Exp.bool(true));
      comparable("Float/Int", false, Exp.float(1.), Exp.int(1));
    },
  ),
  test_case(
    "ty_comparable: parens and ascriptions are transparent",
    `Quick,
    () => {
      comparable("(1)/2", true, Exp.parens(Exp.int(1)), Exp.int(2));
      comparable("1/(2)", true, Exp.int(1), Exp.parens(Exp.int(2)));
      comparable(
        "(1 : Int)/2",
        true,
        Exp.asc(Exp.int(1), Typ.int()),
        Exp.int(2),
      );
      comparable(
        "1/(true : Bool)",
        false,
        Exp.int(1),
        Exp.asc(Exp.bool(true), Typ.bool()),
      );
    },
  ),
  test_case(
    "ty_comparable: functions and indeterminate forms are not",
    `Quick,
    () => {
      let f = Exp.fn(Pat.var("x"), Exp.var("x"), None, None);
      comparable("fun/fun", false, f, f);
      comparable("hole/1", false, Exp.empty_hole(), Exp.int(1));
      comparable("var/1", false, Exp.var("x"), Exp.int(1));
    },
  ),
  test_case(
    "ty_comparable: tuples compare pairwise and by length",
    `Quick,
    () => {
      comparable(
        "(1, true)/(2, false)",
        true,
        Exp.tuple([Exp.int(1), Exp.bool(true)]),
        Exp.tuple([Exp.int(2), Exp.bool(false)]),
      );
      comparable(
        "(1, true)/(true, 1)",
        false,
        Exp.tuple([Exp.int(1), Exp.bool(true)]),
        Exp.tuple([Exp.bool(true), Exp.int(1)]),
      );
      comparable(
        "length mismatch",
        false,
        Exp.tuple([Exp.int(1)]),
        Exp.tuple([Exp.int(1), Exp.int(2)]),
      );
    },
  ),
  test_case(
    "ty_comparable: list elements must all be mutually comparable",
    `Quick,
    () => {
      comparable("[]/[]", true, Exp.list_lit([]), Exp.list_lit([]));
      comparable(
        "[1, 2]/[3]",
        true,
        Exp.list_lit([Exp.int(1), Exp.int(2)]),
        Exp.list_lit([Exp.int(3)]),
      );
      comparable(
        "[1]/[true]",
        false,
        Exp.list_lit([Exp.int(1)]),
        Exp.list_lit([Exp.bool(true)]),
      );
      comparable(
        "[]/[1]",
        true,
        Exp.list_lit([]),
        Exp.list_lit([Exp.int(1)]),
      );
    },
  ),
  test_case(
    "ty_comparable: labels compare by name",
    `Quick,
    () => {
      comparable("a/a", true, Exp.label("a"), Exp.label("a"));
      comparable("a/b", false, Exp.label("a"), Exp.label("b"));
      comparable(
        "a=1/a=2",
        true,
        Exp.tup_label(Exp.label("a"), Exp.int(1)),
        Exp.tup_label(Exp.label("a"), Exp.int(2)),
      );
      comparable(
        "a=1/b=1",
        false,
        Exp.tup_label(Exp.label("a"), Exp.int(1)),
        Exp.tup_label(Exp.label("b"), Exp.int(1)),
      );
    },
  ),
  test_case(
    "ty_comparable: constructors compare by their types",
    `Quick,
    () => {
      let sum = Typ.int();
      let other = Typ.bool();
      comparable(
        "same type",
        true,
        Exp.constructor("A", Some(Some(sum))),
        Exp.constructor("B", Some(Some(sum))),
      );
      comparable(
        "different type",
        false,
        Exp.constructor("A", Some(Some(sum))),
        Exp.constructor("B", Some(Some(other))),
      );
      comparable(
        "untyped constructor",
        false,
        Exp.constructor("A", None),
        Exp.constructor("A", None),
      );
    },
  ),
];

let poly = (msg, expected, d1, d2) =>
  check(option(bool), msg, expected, DHExp.poly_equal(d1, d2));

let poly_equal_tests = [
  test_case(
    "poly_equal: atoms",
    `Quick,
    () => {
      poly("1 = 1", Some(true), Exp.int(1), Exp.int(1));
      poly("1 = 2", Some(false), Exp.int(1), Exp.int(2));
      poly("true = false", Some(false), Exp.bool(true), Exp.bool(false));
      poly("\"a\" = \"a\"", Some(true), Exp.string("a"), Exp.string("a"));
      poly("1. = 1.", Some(true), Exp.float(1.), Exp.float(1.));
      poly("1 = true", Some(false), Exp.int(1), Exp.bool(true));
    },
  ),
  test_case(
    "poly_equal: indeterminate operands give None",
    `Quick,
    () => {
      poly("? = 1", None, Exp.empty_hole(), Exp.int(1));
      poly("x = 1", None, Exp.var("x"), Exp.int(1));
      poly(
        "fun = fun",
        None,
        Exp.fn(Pat.var("x"), Exp.var("x"), None, None),
        Exp.fn(Pat.var("x"), Exp.var("x"), None, None),
      );
      poly("1 = ?", None, Exp.int(1), Exp.empty_hole());
    },
  ),
  test_case(
    "poly_equal: parens and ascriptions are transparent",
    `Quick,
    () => {
      poly("(1) = 1", Some(true), Exp.parens(Exp.int(1)), Exp.int(1));
      poly("1 = (2)", Some(false), Exp.int(1), Exp.parens(Exp.int(2)));
      poly(
        "(1 : Int) = 1",
        Some(true),
        Exp.asc(Exp.int(1), Typ.int()),
        Exp.int(1),
      );
    },
  ),
  test_case(
    "poly_equal: lists",
    `Quick,
    () => {
      let l = xs => Exp.list_lit(List.map(~f=Exp.int, xs));
      poly("[1, 2] = [1, 2]", Some(true), l([1, 2]), l([1, 2]));
      poly("[1, 2] = [2, 1]", Some(false), l([1, 2]), l([2, 1]));
      poly("[1] = [1, 2]", Some(false), l([1]), l([1, 2]));
      poly("[] = []", Some(true), l([]), l([]));
      poly(
        "[?] = [1]",
        None,
        Exp.list_lit([Exp.empty_hole()]),
        Exp.list_lit([Exp.int(1)]),
      );
    },
  ),
  test_case(
    "poly_equal: tuples",
    `Quick,
    () => {
      poly(
        "(1, true) = (1, true)",
        Some(true),
        Exp.tuple([Exp.int(1), Exp.bool(true)]),
        Exp.tuple([Exp.int(1), Exp.bool(true)]),
      );
      poly(
        "(1, true) = (1, false)",
        Some(false),
        Exp.tuple([Exp.int(1), Exp.bool(true)]),
        Exp.tuple([Exp.int(1), Exp.bool(false)]),
      );
    },
  ),
  test_case(
    "poly_equal: labels",
    `Quick,
    () => {
      poly("a = a", Some(true), Exp.label("a"), Exp.label("a"));
      poly("a = b", None, Exp.label("a"), Exp.label("b"));
      poly(
        "a=1 = a=1",
        Some(true),
        Exp.tup_label(Exp.label("a"), Exp.int(1)),
        Exp.tup_label(Exp.label("a"), Exp.int(1)),
      );
      poly(
        "a=1 = a=2",
        Some(false),
        Exp.tup_label(Exp.label("a"), Exp.int(1)),
        Exp.tup_label(Exp.label("a"), Exp.int(2)),
      );
    },
  ),
  test_case(
    "poly_equal: constructors and their applications",
    `Quick,
    () => {
      let ctr = c => Exp.constructor(c, None);
      let ap = (c, d) => Exp.ap(Forward, ctr(c), d);
      poly("A = A", Some(true), ctr("A"), ctr("A"));
      poly("A = B", Some(false), ctr("A"), ctr("B"));
      poly(
        "A(1) = A(1)",
        Some(true),
        ap("A", Exp.int(1)),
        ap("A", Exp.int(1)),
      );
      poly(
        "A(1) = A(2)",
        Some(false),
        ap("A", Exp.int(1)),
        ap("A", Exp.int(2)),
      );
      poly(
        "A(1) = B(1)",
        Some(false),
        ap("A", Exp.int(1)),
        ap("B", Exp.int(1)),
      );
      poly("A = B(1)", Some(false), ctr("A"), ap("B", Exp.int(1)));
      poly("A(1) = A", Some(false), ap("A", Exp.int(1)), ctr("A"));
      poly(
        "A(?) = A(1)",
        None,
        ap("A", Exp.empty_hole()),
        ap("A", Exp.int(1)),
      );
      poly(
        "f(1) = f(1)",
        None,
        Exp.ap(Forward, Exp.var("f"), Exp.int(1)),
        Exp.ap(Forward, Exp.var("f"), Exp.int(1)),
      );
    },
  ),
];

let tests = (
  "DHExp",
  strip_tests
  @ assign_name_tests
  @ ty_subst_tests
  @ ty_comparable_tests
  @ poly_equal_tests,
);
