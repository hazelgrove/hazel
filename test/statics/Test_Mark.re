/* Mark.t's declaration order is its priority order (see the NOTE in
   Mark.re): compare and highest rank marks by constructor position, and
   is_syntax_error builds on highest for expressions and patterns. These
   tests pin that ordering down, plus the serializers that persist marks. */
open Alcotest;
open Language;
open IdTagged.FreshGrammar;

let mark =
  testable(Fmt.using(Mark.show, Fmt.string), (a, b) =>
    String.equal(Mark.show(a), Mark.show(b))
  );

let hole_any = (): Any.t => Exp(Language.Exp.fresh(EmptyHole));

/* One mark per constructor family we rely on, listed in declaration
   order, i.e. from highest to lowest priority. */
let ordered = (): list(Mark.t) => [
  DynamicError(DivideByZero),
  BuiltinError(ArgumentMustBeTuple),
  Free("x"),
  IsBadPartialAp(NoDeferredArgs),
  InexhaustiveMatch([Redundant], hole_any()),
  BadTrivAp(Typ.int()),
  BadOperator("+++"),
  ExpectationMismatch({
    ana: Typ.int(),
    syn: Typ.bool(),
    written_size: None,
    is_undecided: false,
  }),
  BadToken("@"),
  BadLabel(hole_any()),
  InvalidLabel("b", ["a"]),
  UnexpectedLabelSort("a"),
  TPatNotAVar(NotCapitalized),
  TypFreeTypeVariable("a"),
  TypVariableCalled({
    name: "a",
    called: "b",
  }),
  TypParseFailure,
  IsDeferral(InAp),
  FreeConstructor("C"),
  NoMeet(
    Id,
    [
      {
        id: Id.mk(),
        ty: Typ.int(),
      },
      {
        id: Id.mk(),
        ty: Typ.bool(),
      },
    ],
  ),
  Redundant,
  ExpectedConstructor,
  ExpectedSignatureName,
  ExpectedTheoremName,
  ExpectedStringLiteral,
  IsMulti,
  DuplicateLabel("a", Typ.int()),
  DuplicateVar("x", Typ.int()),
];

let compare_tests = [
  test_case(
    "compare follows declaration order",
    `Quick,
    () => {
      let marks = ordered();
      List.iteri(marks, ~f=(i, a) =>
        List.iteri(
          marks,
          ~f=(j, b) => {
            let msg =
              Printf.sprintf("%s vs %s", Mark.show(a), Mark.show(b));
            check(int, msg, Int.compare(i, j), Mark.compare(a, b));
          },
        )
      );
    },
  ),
  test_case(
    "compare ignores constructor payloads",
    `Quick,
    () => {
      check(int, "Free", 0, Mark.compare(Free("a"), Free("b")));
      check(
        int,
        "ExpectationMismatch",
        0,
        Mark.compare(
          ExpectationMismatch({
            ana: Typ.int(),
            syn: Typ.bool(),
            written_size: None,
            is_undecided: false,
          }),
          ExpectationMismatch({
            ana: Typ.string(),
            syn: Typ.float(),
            written_size: None,
            is_undecided: false,
          }),
        ),
      );
    },
  ),
];

let highest_tests = [
  test_case("highest of no marks is None", `Quick, () =>
    check(option(mark), "[]", None, Mark.highest([]))
  ),
  test_case("highest of one mark is that mark", `Quick, () =>
    check(
      option(mark),
      "[Redundant]",
      Some(Redundant),
      Mark.highest([Redundant]),
    )
  ),
  test_case(
    "highest picks the earliest-declared mark in any position",
    `Quick,
    () => {
      check(
        option(mark),
        "first",
        Some(Free("x")),
        Mark.highest([Free("x"), Redundant, IsMulti]),
      );
      check(
        option(mark),
        "middle",
        Some(Free("x")),
        Mark.highest([Redundant, Free("x"), IsMulti]),
      );
      check(
        option(mark),
        "last",
        Some(Free("x")),
        Mark.highest([Redundant, IsMulti, Free("x")]),
      );
      check(
        option(mark),
        "all",
        Some(DynamicError(DivideByZero)),
        Mark.highest(List.rev(ordered())),
      );
    },
  ),
  test_case("highest keeps the first of equally-ranked marks", `Quick, () =>
    check(
      option(mark),
      "Free(a) before Free(b)",
      Some(Free("a")),
      Mark.highest([Redundant, Free("a"), Free("b")]),
    )
  ),
];

let syntax_error_tests = [
  test_case("A bad token or multi-hole on top is a syntax error", `Quick, () => {
    List.iter(
      [Sort.Exp, Sort.Pat, Sort.Label, Sort.Sig, Sort.MPat],
      ~f=sort => {
        let s = Sort.show(sort);
        check(
          bool,
          s ++ " BadToken",
          true,
          Mark.is_syntax_error(sort, [BadToken("@")]),
        );
        check(
          bool,
          s ++ " IsMulti",
          true,
          Mark.is_syntax_error(
            sort,
            [DuplicateVar("x", Typ.int()), IsMulti],
          ),
        );
        check(bool, s ++ " no marks", false, Mark.is_syntax_error(sort, []));
        check(
          bool,
          s ++ " type error only",
          false,
          Mark.is_syntax_error(sort, [Free("x")]),
        );
      },
    )
  }),
  test_case(
    "Exp: TypParseFailure is not an expression syntax error", `Quick, () =>
    check(
      bool,
      "TypParseFailure",
      false,
      Mark.is_syntax_error(Exp, [TypParseFailure]),
    )
  ),
  test_case(
    "Typ: any bad token or parse failure counts",
    `Quick,
    () => {
      check(
        bool,
        "BadToken under Free",
        true,
        Mark.is_syntax_error(Typ, [Free("x"), BadToken("@")]),
      );
      check(
        bool,
        "TypParseFailure",
        true,
        Mark.is_syntax_error(
          Typ,
          [TypFreeTypeVariable("a"), TypParseFailure],
        ),
      );
      check(bool, "IsMulti", false, Mark.is_syntax_error(Typ, [IsMulti]));
      check(bool, "no marks", false, Mark.is_syntax_error(Typ, []));
    },
  ),
  test_case("Other sorts never report syntax errors", `Quick, () =>
    List.iter(
      [
        Sort.Drv(Jdmt),
        Sort.Any,
        /* TPat -> false is current behavior, tracked as a potential bug in
           #3336; not enshrined as permanent spec. */
        Sort.TPat,
        Sort.Rul,
        Sort.Mod,
      ],
      ~f=sort =>
      check(
        bool,
        Sort.show(sort),
        false,
        Mark.is_syntax_error(sort, [BadToken("@"), TypParseFailure]),
      )
    )
  ),
];

let serialization_tests = [
  test_case("Marks survive a yojson round trip", `Quick, () =>
    List.iter(ordered(), ~f=m =>
      check(mark, Mark.show(m), m, Mark.t_of_yojson(Mark.yojson_of_t(m)))
    )
  ),
  test_case("Marks survive a sexp round trip", `Quick, () =>
    List.iter(ordered(), ~f=m =>
      check(mark, Mark.show(m), m, Mark.t_of_sexp(Mark.sexp_of_t(m)))
    )
  ),
];

/* For any non-empty list of marks, Mark.highest picks an element whose rank is
   less than or equal to every mark in the list. */
let highest_is_minimum = (marks: list(Mark.t)): bool =>
  switch (Mark.highest(marks)) {
  | None => List.is_empty(marks)
  | Some(best) =>
    List.mem(marks, best, ~equal=Alcotest.equal(mark))
    && List.for_all(marks, ~f=m => Mark.compare(best, m) <= 0)
  };

let highest_law =
  QuickAndSlow.law(
    ~quick=50,
    ~count=500,
    "highest picks the highest-priority mark in any list",
    QCheck.make(
      ~print=ms => String.concat(~sep=", ", List.map(ms, ~f=Mark.show)),
      QCheck.Gen.(
        list_size(
          int_range(1, 8),
          oneof_list([Mark.Free("y"), ...ordered()]),
        )
      ),
    ),
    highest_is_minimum,
  );

let tests = (
  "Statics.Mark",
  compare_tests
  @ highest_tests
  @ highest_law
  @ syntax_error_tests
  @ serialization_tests,
);
