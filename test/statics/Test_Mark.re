/* Mark.t's declaration order determines message priority. The Problems
   panel classifies syntax independently of that order. */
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
  TypWantPath,
  TypParseFailure,
  IsDeferral(InAp),
  FreeConstructor("C"),
  CtrExtraArg("B"),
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
        Some(BuiltinError(ArgumentMustBeTuple)),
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

/* A higher-priority message such as Redundant cannot hide broken
   syntax in the Problems panel, whichever mark comes first. */
let syntax_survives_another_mark = (before, last) => {
  let syntax = Mark.is_syntax_error;
  Bool.equal(syntax(before @ [last]), syntax(before) || syntax([last]));
};

let syntax_error_tests = [
  test_case(
    "Which marks report broken syntax",
    `Quick,
    () => {
      check(bool, "no marks", false, Mark.is_syntax_error([]));
      check(
        list(mark),
        "syntax marks",
        [BadToken("@"), TypParseFailure, IsMulti],
        List.filter(ordered(), ~f=m => Mark.is_syntax_error([m])),
      );
    },
  ),
  test_case(
    "Any syntax mark decides the category",
    `Quick,
    () => {
      let marks = ordered();
      let prefixes =
        List.concat_map(marks, ~f=a =>
          [[a], ...List.map(marks, ~f=b => [a, b])]
        );
      List.iter(prefixes, ~f=before =>
        List.iter(marks, ~f=last =>
          if (!syntax_survives_another_mark(before, last)) {
            failf(
              "syntax_survives_another_mark: %s",
              String.concat(
                ~sep=", ",
                List.map(before @ [last], ~f=Mark.show),
              ),
            );
          }
        )
      );
    },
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

let tests = (
  "Statics.Mark",
  compare_tests @ highest_tests @ syntax_error_tests @ serialization_tests,
);
