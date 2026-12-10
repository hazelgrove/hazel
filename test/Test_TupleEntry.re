open Alcotest;
open Language;
module F = IdTagged.FreshGrammar;
let tests = (
  "TupleEntry",
  [
    test_case(
      "Alias-aware type equality distinguishes unknown and absent labels",
      `Quick,
      () => {
        let unknown_label =
          F.Typ.prod_entries([
            F.Typ.labeled'(F.Label.empty_hole(), F.Typ.int()),
            Grammar.Unlabeled(F.Typ.int()),
          ]);
        let unlabeled = F.Typ.prod([F.Typ.int(), F.Typ.int()]);
        check(
          Alcotest.bool,
          "unknown label is not absent",
          false,
          Typ.equal_up_to_aliases(Ctx.empty, unknown_label, unlabeled),
        );
      },
    ),
    test_case("Unknown labels survive unboxing and extension", `Quick, () => {
      List.iter(
        [
          F.Label.empty_hole(),
          F.Label.invalid("bad"),
          F.Label.multi_hole([Exp(F.Exp.int(1))]),
        ],
        ~f=label => {
          let entry = F.Exp.labeled'(label, F.Exp.int(1));
          let tuple = F.Exp.tuple_entries([entry]);
          let entries =
            switch (Unboxing.unbox(TupleEntries, tuple)) {
            | Matches(entries) => entries
            | IndetMatch
            | DoesNotMatch => fail("tuple should unbox")
            };
          check(
            testable(Exp.pp, Exp.fast_equal),
            "unboxing keeps the label",
            tuple,
            F.Exp.tuple_entries(entries),
          );
          check(
            option(Alcotest.bool),
            "unknown is not known-unlabeled",
            None,
            TupleEntry.labels_agree(entry, Grammar.Unlabeled(F.Exp.int(1))),
          );
          check(
            Alcotest.bool,
            "unknown is not a positional argument",
            true,
            Option.is_none(TupleEntry.unlabeled_value(entry)),
          );
          let expected =
            F.Exp.tuple_entries([entry, F.Exp.labeled("b", F.Exp.int(2))]);
          check(
            testable(Exp.pp, Exp.fast_equal),
            "extension keeps the label",
            expected,
            F.Exp.tuple_entries(
              TupleEntry.extension(
                entries,
                [F.Exp.labeled("b", F.Exp.int(2))],
              ),
            ),
          );
        },
      )
    }),
    test_case(
      "Explicit nonlabels and plain entries are positional", `Quick, () => {
      List.iter(
        [
          Grammar.Unlabeled(F.Exp.int(1)),
          F.Exp.labeled'(F.Label.explicit_non_label(), F.Exp.int(1)),
        ],
        ~f=entry => {
          check(
            option(Alcotest.bool),
            "labels agree",
            Some(true),
            TupleEntry.labels_agree(entry, Grammar.Unlabeled(F.Exp.int(1))),
          );
          check(
            Alcotest.bool,
            "positional argument",
            true,
            Option.is_some(TupleEntry.unlabeled_value(entry)),
          );
        },
      )
    }),
  ],
);
