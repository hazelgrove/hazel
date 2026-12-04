open Language;
open Test_Statics_Prelude;
open Alcotest;
open TempGrammar;
open Typ;

module ToLvsOperation = {
  let tests = [
    fully_consistent_typecheck(
      "to_lvs operation with elements of the same type",
      "to_lvs((a=1, b=2, c=3, d=4))",
      Some(
        list(
          prod([
            tup_label(label("label"), string()),
            tup_label(label("value"), int()),
          ]),
        ),
      ),
    ),
    fully_consistent_typecheck(
      "to_lvs operation with type alias and autolabels",
      {|type Entry =(name=String, age=Int, quiz1=Int, quiz2=Int, midterm=Int, quiz3=Int, quiz4=Int, final=Int) in
        to_lvs(("bob",   12, 8, 9, 77, 7, 9, 87) : Entry)|},
      Some(
        list(
          prod([
            tup_label(label("label"), string()),
            tup_label(label("value"), unknown(Internal)),
          ]),
        ),
      ),
    ),
    test_case("to_lvs operation with missing labels", `Quick, () =>
      annotated_tree_test(
        "to_lvs(1, 2)",
        list(
          prod([
            tup_label(label("label"), string()),
            tup_label(label("value"), unknown(Internal)),
          ]),
        ),
        ({tag}) =>
        IdTagged.FreshGrammar.(
          Exp.(
            tag(
              Marks([
                BuiltinError(
                  ToLvsMissingLabelsOnTuple(
                    Typ.(
                      list(
                        prod([
                          tup_label(label("label"), string()),
                          tup_label(label("value"), unknown(Internal)),
                        ]),
                      )
                    ),
                  ),
                ),
              ]),
              ap(Forward, var("to_lvs"), tuple([int(1), int(2)])),
            )
          )
        )
      )
    ),
    test_case("to_lvs operation applied to non-tuple", `Quick, () =>
      annotated_tree_test(
        "to_lvs(1)",
        list(
          prod([
            tup_label(label("label"), string()),
            tup_label(label("value"), unknown(Internal)),
          ]),
        ),
        ({tag}) =>
        IdTagged.FreshGrammar.(
          Exp.(
            tag(
              Marks([
                BuiltinError(
                  ToLvsMissingLabelsOnTuple(
                    Typ.(
                      list(
                        prod([
                          tup_label(label("label"), string()),
                          tup_label(label("value"), unknown(Internal)),
                        ]),
                      )
                    ),
                  ),
                ),
              ]),
              ap(Forward, var("to_lvs"), int(1)),
            )
          )
        )
      )
    ),
    test_case(
      "to_lvs operation applied to value with unknown type", `Quick, () =>
      annotated_tree_test(
        "to_lvs(?)",
        list(
          prod([
            tup_label(label("label"), string()),
            tup_label(label("value"), unknown(Internal)),
          ]),
        ),
        _ =>
        IdTagged.FreshGrammar.(
          Exp.(ap(Forward, var("to_lvs"), empty_hole()))
        )
      )
    ),
    test_case(
      "to_lvs operation applied to tuple with unknown entry", `Quick, () =>
      annotated_tree_test(
        "to_lvs((?, b=2))",
        list(
          prod([
            tup_label(label("label"), string()),
            tup_label(label("value"), int()),
          ]),
        ),
        _ =>
        IdTagged.FreshGrammar.(
          Exp.(
            ap(
              Forward,
              var("to_lvs"),
              tuple([empty_hole(), tup_label(label("b"), int(2))]),
            )
          )
        )
      )
    ),
    test_case("to_lvs operation with hole in tuple label position", `Quick, () =>
      annotated_tree_test(
        "to_lvs((?=1, b=2, c=3))",
        list(
          prod([
            tup_label(label("label"), string()),
            tup_label(label("value"), int()),
          ]),
        ),
        _ =>
        IdTagged.FreshGrammar.(
          Exp.(
            ap(
              Forward,
              var("to_lvs"),
              tuple([
                tup_label(empty_hole(), int(1)),
                tup_label(label("b"), int(2)),
                tup_label(label("c"), int(3)),
              ]),
            )
          )
        )
      )
    ),
  ];
};

module ProjectLabels = {
  let tests = [
    test_case("project_labels with appropriate labels", `Quick, () =>
      annotated_tree_test(
        {|project_labels((a=1,b=true,c=3.0), `c`, `a`, `c`)|},
        prod([float(), int(), float()]),
        _ =>
        IdTagged.FreshGrammar.(
          Exp.(
            ap(
              Forward,
              var("project_labels"),
              tuple([
                tuple([
                  tup_label(label("a"), int(1)),
                  tup_label(label("b"), bool(true)),
                  tup_label(label("c"), float(3.0)),
                ]),
                label("c"),
                label("a"),
                label("c"),
              ]),
            )
          )
        )
      )
    ),
    fully_consistent_typecheck(
      "project_labels with single appropriate labels",
      {|project_labels((a=1, b=true, c=3), `a`)|},
      Some(prod([int()])),
    ),
    test_case("project_labels with non-label", `Quick, () =>
      annotated_tree_test(
        {|project_labels((a=1, b=true, c=3), `a`, 3, `c`)|},
        prod([int(), unknown(Internal), int()]),
        ({tag}) =>
        IdTagged.FreshGrammar.(
          Exp.(
            ap(
              Forward,
              var("project_labels"),
              tuple([
                tuple([
                  tup_label(label("a"), int(1)),
                  tup_label(label("b"), bool(true)),
                  tup_label(label("c"), int(3)),
                ]),
                label("a"),
                tag(Marks([BadLabel(Exp(Exp.int(3)))]), int(3)),
                label("c"),
              ]),
            )
          )
        )
      )
    ),
    fully_consistent_typecheck(
      "project_labels with holes for labels",
      {|project_labels((a=1, b="", c=true), `a`, ?, `c`)|},
      Some(prod([int(), unknown(Internal), bool()])),
    ),
    test_case("project_labels with label not in tuple", `Quick, () =>
      annotated_tree_test(
        {|project_labels((a=1, b=true, c=3), `d`)|},
        prod([unknown(Internal)]),
        ({tag}) =>
        IdTagged.FreshGrammar.(
          Exp.(
            ap(
              Forward,
              var("project_labels"),
              tuple([
                tuple([
                  tup_label(label("a"), int(1)),
                  tup_label(label("b"), bool(true)),
                  tup_label(label("c"), int(3)),
                ]),
                tag(
                  Marks([
                    UnexpectedLabelSort("d"),
                    InvalidLabel("d", ["a", "b", "c"]),
                  ]),
                  label("d"),
                ),
              ]),
            )
          )
        )
      )
    ),
    test_case("project_labels with a single tuple and no labels", `Quick, () =>
      annotated_tree_test(
        {|project_labels(1, 2, 3)|},
        prod([unknown(Internal), unknown(Internal)]),
        ({tag}) =>
        IdTagged.FreshGrammar.(
          Exp.(
            ap(
              Forward,
              var("project_labels"),
              tuple([
                tag(Marks([BuiltinError(ArgumentMustBeTuple)]), int(1)),
                tag(Marks([BadLabel(Exp(Exp.int(2)))]), int(2)),
                tag(Marks([BadLabel(Exp(Exp.int(3)))]), int(3)),
              ]),
            )
          )
        )
      )
    ),
    test_case(
      "project_labels with a single tuple in parens and no labels", `Quick, () =>
      annotated_tree_test(
        {|project_labels((1, 2, 3))|}, unknown(Internal), ({tag}) =>
        IdTagged.FreshGrammar.(
          Exp.(
            tag(
              Marks([BuiltinError(AtLeast2Arguments)]),
              ap(
                Forward,
                var("project_labels"),
                parens(tuple([int(1), int(2), int(3)])),
              ),
            )
          )
        )
      )
    ),
    test_case("project_labels called with single arg", `Quick, () =>
      annotated_tree_test({|project_labels(1)|}, unknown(Internal), ({tag}) =>
        IdTagged.FreshGrammar.(
          Exp.(
            tag(
              Marks([BuiltinError(AtLeast2Arguments)]),
              ap(Forward, var("project_labels"), int(1)),
            )
          )
        )
      )
    ),
    test_case("project_labels with no args", `Quick, () =>
      annotated_tree_test({|project_labels()|}, unknown(Internal), ({tag}) =>
        IdTagged.FreshGrammar.(
          Exp.(
            tag(
              Marks([BuiltinError(AtLeast2Arguments)]),
              ap(
                // Has to be on the ap to show up
                Forward,
                var("project_labels"),
                tuple([]),
              ),
            )
          )
        )
      )
    ),
    test_case("project_labels with first arg unknown type", `Quick, () =>
      annotated_tree_test(
        {|project_labels(?, `a`)|}, prod([unknown(Internal)]), _ =>
        IdTagged.FreshGrammar.(
          Exp.(
            ap(
              Forward,
              var("project_labels"),
              tuple([empty_hole(), label("a")]),
            )
          )
        )
      )
    ),
    test_case("project_labels with hole in tuple label position", `Quick, () =>
      annotated_tree_test(
        {|project_labels((?=1, b=true, c=3), `b`, `c`)|},
        prod([bool(), int()]),
        _ =>
        IdTagged.FreshGrammar.(
          Exp.(
            ap(
              Forward,
              var("project_labels"),
              tuple([
                tuple([
                  tup_label(empty_hole(), int(1)),
                  tup_label(label("b"), bool(true)),
                  tup_label(label("c"), int(3)),
                ]),
                label("b"),
                label("c"),
              ]),
            )
          )
        )
      )
    ),
    test_case("project labels with a single labeled entry", `Quick, () => {
      annotated_tree_test(
        {|project_labels(b=3)|}, unknown(Internal), ({tag}) =>
        IdTagged.FreshGrammar.(
          Exp.(
            tag(
              Marks([BuiltinError(AtLeast2Arguments)]),
              ap(
                Forward,
                var("project_labels"),
                tuple([tup_label(label("b"), int(3))]),
              ),
            )
          )
        )
      )
    }),
    test_case("project_labels with deferral as first arg", `Quick, () => {
      annotated_tree_test(
        {|project_labels(_, `a`, `b`)|},
        arrow(unknown(Internal), unknown(Internal)),
        _ =>
        IdTagged.FreshGrammar.(
          Exp.(
            deferred_ap(
              var("project_labels"),
              [deferral(InAp), label("a"), label("b")],
            )
          )
        )
      )
    }),
    test_case("project_labels with deferral in subsequent args", `Quick, () => {
      annotated_tree_test(
        {|project_labels((a=1, b=true, c=3), `a`, _, `c`)|},
        prod([int(), unknown(Internal), int()]),
        ({tag}) =>
        IdTagged.FreshGrammar.(
          Exp.(
            ap(
              Forward,
              var("project_labels"),
              tuple([
                tuple([
                  tup_label(label("a"), int(1)),
                  tup_label(label("b"), bool(true)),
                  tup_label(label("c"), int(3)),
                ]),
                label("a"),
                tag(
                  Marks([BadLabel(Exp(Exp.deferral(InAp)))]),
                  deferral(InAp),
                ),
                label("c"),
              ]),
            )
          )
        )
      )
    }),
    test_case("project_labels with single deferral - arity error", `Quick, () => {
      annotated_tree_test({|project_labels(_)|}, unknown(Internal), ({tag}) =>
        IdTagged.FreshGrammar.(
          Exp.(
            tag(
              Marks([BuiltinError(AtLeast2Arguments)]),
              deferred_ap(var("project_labels"), [deferral(InAp)]),
            )
          )
        )
      )
    }),
  ];
};

module SelectLabels = {
  let tests = [
    test_case("select_labels with appropriate labels", `Quick, () =>
      annotated_tree_test(
        {|select_labels((a=1, b=true, c=3), `a`, `b`)|},
        prod([
          tup_label(label("a"), int()),
          tup_label(label("b"), bool()),
        ]),
        _ =>
        IdTagged.FreshGrammar.(
          Exp.(
            ap(
              Forward,
              var("select_labels"),
              tuple([
                tuple([
                  tup_label(label("a"), int(1)),
                  tup_label(label("b"), bool(true)),
                  tup_label(label("c"), int(3)),
                ]),
                label("a"),
                label("b"),
              ]),
            )
          )
        )
      )
    ),
    test_case("select_labels with more appropriate labels", `Quick, () =>
      annotated_tree_test(
        {|select_labels((a=1,b=2,c=3), `c`, `a`, `c`)|},
        prod([
          tup_label(label("c"), int()),
          tup_label(label("a"), int()),
          tup_label(label("c"), int()),
        ]),
        _ =>
        IdTagged.FreshGrammar.(
          Exp.(
            ap(
              Forward,
              var("select_labels"),
              tuple([
                tuple([
                  tup_label(label("a"), int(1)),
                  tup_label(label("b"), int(2)),
                  tup_label(label("c"), int(3)),
                ]),
                label("c"),
                label("a"),
                label("c"),
              ]),
            )
          )
        )
      )
    ),
    test_case("select_labels with non-label", `Quick, () =>
      annotated_tree_test(
        {|select_labels((a=1, b=true, c=3), `a`, 3, `c`)|},
        prod([
          tup_label(label("a"), int()),
          unknown(Internal),
          tup_label(label("c"), int()),
        ]),
        ({tag}) =>
        IdTagged.FreshGrammar.(
          Exp.(
            ap(
              Forward,
              var("select_labels"),
              tuple([
                tuple([
                  tup_label(label("a"), int(1)),
                  tup_label(label("b"), bool(true)),
                  tup_label(label("c"), int(3)),
                ]),
                label("a"),
                tag(Marks([BadLabel(Exp(Exp.int(3)))]), int(3)),
                label("c"),
              ]),
            )
          )
        )
      )
    ),
    test_case("select_labels with holes for labels", `Quick, () =>
      annotated_tree_test(
        {|select_labels((a=1, b="", c=true), `a`, ?, `c`)|},
        prod([
          tup_label(label("a"), int()),
          unknown(Internal),
          tup_label(label("c"), bool()),
        ]),
        _ =>
        IdTagged.FreshGrammar.(
          Exp.(
            ap(
              Forward,
              var("select_labels"),
              tuple([
                tuple([
                  tup_label(label("a"), int(1)),
                  tup_label(label("b"), string("")),
                  tup_label(label("c"), bool(true)),
                ]),
                label("a"),
                empty_hole(),
                label("c"),
              ]),
            )
          )
        )
      )
    ),
    test_case("select_labels with label not in tuple", `Quick, () =>
      annotated_tree_test(
        {|select_labels((a=1, b=true, c=3), `d`)|},
        prod([unknown(Internal)]),
        ({tag}) =>
        IdTagged.FreshGrammar.(
          Exp.(
            ap(
              Forward,
              var("select_labels"),
              tuple([
                tuple([
                  tup_label(label("a"), int(1)),
                  tup_label(label("b"), bool(true)),
                  tup_label(label("c"), int(3)),
                ]),
                tag(
                  Marks([
                    UnexpectedLabelSort("d"),
                    InvalidLabel("d", ["a", "b", "c"]),
                  ]),
                  label("d"),
                ),
              ]),
            )
          )
        )
      )
    ),
    test_case("select_labels with a single tuple and no labels", `Quick, () =>
      annotated_tree_test(
        {|select_labels(1, 2, 3)|},
        prod([unknown(Internal), unknown(Internal)]),
        ({tag}) =>
        IdTagged.FreshGrammar.(
          Exp.(
            ap(
              Forward,
              var("select_labels"),
              tuple([
                tag(Marks([BuiltinError(ArgumentMustBeTuple)]), int(1)),
                tag(Marks([BadLabel(Exp(Exp.int(2)))]), int(2)),
                tag(Marks([BadLabel(Exp(Exp.int(3)))]), int(3)),
              ]),
            )
          )
        )
      )
    ),
    test_case("select_labels called with single arg", `Quick, () =>
      annotated_tree_test({|select_labels(1)|}, unknown(Internal), ({tag}) =>
        IdTagged.FreshGrammar.(
          Exp.(
            tag(
              Marks([BuiltinError(AtLeast2Arguments)]),
              ap(Forward, var("select_labels"), int(1)),
            )
          )
        )
      )
    ),
    test_case("select_labels with no args", `Quick, () =>
      annotated_tree_test({|select_labels()|}, unknown(Internal), ({tag}) =>
        IdTagged.FreshGrammar.(
          Exp.(
            tag(
              Marks([BuiltinError(AtLeast2Arguments)]),
              ap(Forward, var("select_labels"), tuple([])),
            )
          )
        )
      )
    ),
    test_case("select_labels with first arg unknown type", `Quick, () =>
      annotated_tree_test(
        {|select_labels(?, `a`)|}, prod([unknown(Internal)]), _ =>
        IdTagged.FreshGrammar.(
          Exp.(
            ap(
              Forward,
              var("select_labels"),
              tuple([empty_hole(), label("a")]),
            )
          )
        )
      )
    ),
    test_case("select_labels with hole in tuple label position", `Quick, () =>
      annotated_tree_test(
        {|select_labels((?=1, b=true, c=3), `b`, `c`)|},
        prod([
          tup_label(label("b"), bool()),
          tup_label(label("c"), int()),
        ]),
        _ =>
        IdTagged.FreshGrammar.(
          Exp.(
            ap(
              Forward,
              var("select_labels"),
              tuple([
                tuple([
                  tup_label(empty_hole(), int(1)),
                  tup_label(label("b"), bool(true)),
                  tup_label(label("c"), int(3)),
                ]),
                label("b"),
                label("c"),
              ]),
            )
          )
        )
      )
    ),
    test_case("select_labels with deferral as first arg", `Quick, () => {
      annotated_tree_test(
        {|select_labels(_, `a`, `b`)|},
        arrow(unknown(Internal), unknown(Internal)),
        _ =>
        IdTagged.FreshGrammar.(
          Exp.(
            deferred_ap(
              var("select_labels"),
              [deferral(InAp), label("a"), label("b")],
            )
          )
        )
      )
    }),
    test_case("select_labels with deferral in subsequent args", `Quick, () => {
      annotated_tree_test(
        {|select_labels((a=1, b=true, c=3), `a`, _, `c`)|},
        prod([
          tup_label(label("a"), int()),
          unknown(Internal),
          tup_label(label("c"), int()),
        ]),
        ({tag}) =>
        IdTagged.FreshGrammar.(
          Exp.(
            ap(
              Forward,
              var("select_labels"),
              tuple([
                tuple([
                  tup_label(label("a"), int(1)),
                  tup_label(label("b"), bool(true)),
                  tup_label(label("c"), int(3)),
                ]),
                label("a"),
                tag(
                  Marks([BadLabel(Exp(Exp.deferral(InAp)))]),
                  deferral(InAp),
                ),
                label("c"),
              ]),
            )
          )
        )
      )
    }),
    test_case("select_labels with single deferral - arity error", `Quick, () => {
      annotated_tree_test({|select_labels(_)|}, unknown(Internal), ({tag}) =>
        IdTagged.FreshGrammar.(
          Exp.(
            tag(
              Marks([BuiltinError(AtLeast2Arguments)]),
              deferred_ap(var("select_labels"), [deferral(InAp)]),
            )
          )
        )
      )
    }),
  ];
};

module GroupByLabel = {
  let tests = [
    fully_consistent_typecheck(
      "group_by_label with single tuple",
      {|group_by_label([(a="hello", b=3, c=4)], `a`)|},
      Some(unknown(Internal)),
    ),
    fully_consistent_typecheck(
      "group_by_label with multiple tuples",
      {|group_by_label([(a="hello", b=3, c=4), (a="World", b=2, c=2)], `a`)|},
      Some(unknown(Internal)),
    ),
    test_case("group_by_label with missing label", `Quick, () =>
      annotated_tree_test(
        {|group_by_label([(a="hello", b=3)], `c`)|},
        unknown(Internal),
        ({tag}) =>
        IdTagged.FreshGrammar.(
          Exp.(
            ap(
              Forward,
              var("group_by_label"),
              tuple([
                list_lit([
                  tuple([
                    tup_label(label("a"), string("hello")),
                    tup_label(label("b"), int(3)),
                  ]),
                ]),
                tag(Marks([InvalidLabel("c", ["a", "b"])]), label("c")),
              ]),
            )
          )
        )
      )
    ),
    test_case("group_by_label with non-string pivot field", `Quick, () =>
      annotated_tree_test(
        {|group_by_label([(a=1, b=3)], `a`)|}, unknown(Internal), ({tag}) =>
        IdTagged.FreshGrammar.(
          Exp.(
            ap(
              Forward,
              var("group_by_label"),
              tuple([
                list_lit([
                  tuple([
                    tup_label(label("a"), int(1)),
                    tup_label(label("b"), int(3)),
                  ]),
                ]),
                tag(
                  Marks([BuiltinError(PivotLabelIsNotString(Typ.int()))]),
                  label("a"),
                ),
              ]),
            )
          )
        )
      )
    ),
    test_case("group_by_label with non-label second argument", `Quick, () =>
      annotated_tree_test(
        {|group_by_label([(a="hello", b=3)], 5)|},
        unknown(Internal),
        ({tag}) =>
        IdTagged.FreshGrammar.(
          Exp.(
            ap(
              Forward,
              var("group_by_label"),
              tuple([
                list_lit([
                  tuple([
                    tup_label(label("a"), string("hello")),
                    tup_label(label("b"), int(3)),
                  ]),
                ]),
                tag(Marks([BadLabel(Exp(Exp.int(5)))]), int(5)),
              ]),
            )
          )
        )
      )
    ),
    test_case("group_by_label with non-list first argument", `Quick, () =>
      annotated_tree_test(
        {|group_by_label(5, `a`)|}, unknown(Internal), ({tag}) =>
        IdTagged.FreshGrammar.(
          Exp.(
            ap(
              Forward,
              var("group_by_label"),
              tuple([
                tag(
                  Marks([BuiltinError(ArgumentMustBeListOfTuples)]),
                  int(5),
                ),
                label("a"),
              ]),
            )
          )
        )
      )
    ),
    test_case("group_by_label with extra arguments", `Quick, () =>
      annotated_tree_test(
        {|group_by_label([(a="hello", b=3)], `a`, `b`)|},
        unknown(Internal),
        ({tag}) =>
        IdTagged.FreshGrammar.(
          Exp.(
            tag(
              Marks([BuiltinError(Exactly2Arguments)]),
              ap(
                Forward,
                var("group_by_label"),
                tuple([
                  list_lit([
                    tuple([
                      tup_label(label("a"), string("hello")),
                      tup_label(label("b"), int(3)),
                    ]),
                  ]),
                  tag(Marks([UnexpectedLabelSort("a")]), label("a")),
                  tag(Marks([UnexpectedLabelSort("b")]), label("b")),
                ]),
              ),
            )
          )
        )
      )
    ),
    test_case("group_by_label with hole in tuple label position", `Quick, () =>
      annotated_tree_test(
        {|group_by_label([(a="hello", ?=3, c=4)], `a`)|}, unknown(Internal), _ =>
        IdTagged.FreshGrammar.(
          Exp.(
            ap(
              Forward,
              var("group_by_label"),
              tuple([
                list_lit([
                  tuple([
                    tup_label(label("a"), string("hello")),
                    tup_label(empty_hole(), int(3)),
                    tup_label(label("c"), int(4)),
                  ]),
                ]),
                label("a"),
              ]),
            )
          )
        )
      )
    ),
    test_case("primitive pivot with unknown type in first arg", `Quick, () =>
      annotated_tree_test({|group_by_label(?, `a`)|}, unknown(Internal), _ =>
        IdTagged.FreshGrammar.(
          Exp.(
            ap(
              Forward,
              var("group_by_label"),
              tuple([empty_hole(), label("a")]),
            )
          )
        )
      )
    ),
    test_case("primitive pivot with unknown type inside list", `Quick, () =>
      annotated_tree_test(
        {|group_by_label([(a="hello", b=3):?], `b`)|}, unknown(Internal), _ =>
        IdTagged.FreshGrammar.(
          Exp.(
            ap(
              Forward,
              var("group_by_label"),
              tuple([
                list_lit([
                  asc(
                    tuple([
                      tup_label(label("a"), string("hello")),
                      tup_label(label("b"), int(3)),
                    ]),
                    Typ.unknown(Internal),
                  ),
                ]),
                label("b"),
              ]),
            )
          )
        )
      )
    ),
    test_case(
      "primitive pivot with ascription to unknown in label position",
      `Quick,
      () =>
      annotated_tree_test(
        {|group_by_label([(a="hello", b=3)], `a` : ?)|},
        unknown(Internal),
        ({tag}) =>
        IdTagged.FreshGrammar.(
          Exp.(
            ap(
              Forward,
              var("group_by_label"),
              tuple([
                list_lit([
                  tuple([
                    tup_label(label("a"), string("hello")),
                    tup_label(label("b"), int(3)),
                  ]),
                ]),
                tag(
                  Marks([
                    BadLabel(
                      Exp(
                        TempGrammar.(
                          Exp.(asc(label("a"), Typ.unknown(Internal)))
                        ),
                      ),
                    ),
                  ]),
                  asc(
                    tag(Marks([UnexpectedLabelSort("a")]), label("a")),
                    Typ.unknown(Internal),
                  ),
                ),
              ]),
            )
          )
        )
      )
    ),
    test_case("group_by_label with single deferral - arity error", `Quick, () => {
      annotated_tree_test({|group_by_label(_)|}, unknown(Internal), ({tag}) =>
        IdTagged.FreshGrammar.(
          Exp.(
            tag(
              Marks([BuiltinError(Exactly2Arguments)]),
              deferred_ap(var("group_by_label"), [deferral(InAp)]),
            )
          )
        )
      )
    }),
    test_case("group_by_label with three deferrals - arity error", `Quick, () => {
      annotated_tree_test(
        {|group_by_label(_, _, _)|}, unknown(Internal), ({tag}) =>
        IdTagged.FreshGrammar.(
          Exp.(
            tag(
              Marks([BuiltinError(Exactly2Arguments)]),
              deferred_ap(
                var("group_by_label"),
                [deferral(InAp), deferral(InAp), deferral(InAp)],
              ),
            )
          )
        )
      )
    }),
  ];
};

module OmitLabels = {
  let tests = [
    test_case("omit_labels with appropriate labels", `Quick, () =>
      annotated_tree_test(
        {|omit_labels((a=1, b=true, c=3), `a`, `b`)|},
        prod([tup_label(label("c"), int())]),
        _ =>
        IdTagged.FreshGrammar.(
          Exp.(
            ap(
              Forward,
              var("omit_labels"),
              tuple([
                tuple([
                  tup_label(label("a"), int(1)),
                  tup_label(label("b"), bool(true)),
                  tup_label(label("c"), int(3)),
                ]),
                label("a"),
                label("b"),
              ]),
            )
          )
        )
      )
    ),
    test_case("omit_labels with non-label", `Quick, () =>
      annotated_tree_test(
        {|omit_labels((a=1, b=true, c=3), `a`, 3, `c`)|},
        prod([tup_label(label("b"), bool())]),
        ({tag}) =>
        IdTagged.FreshGrammar.(
          Exp.(
            ap(
              Forward,
              var("omit_labels"),
              tuple([
                tuple([
                  tup_label(label("a"), int(1)),
                  tup_label(label("b"), bool(true)),
                  tup_label(label("c"), int(3)),
                ]),
                label("a"),
                tag(Marks([BadLabel(Exp(Exp.int(3)))]), int(3)),
                label("c"),
              ]),
            )
          )
        )
      )
    ),
    test_case("omit_labels with holes for labels to omit", `Quick, () =>
      annotated_tree_test(
        {|omit_labels((a=1, b="", c=true), `a`, ?, `c`)|},
        prod([tup_label(label("b"), string())]),
        _ =>
        IdTagged.FreshGrammar.(
          Exp.(
            ap(
              Forward,
              var("omit_labels"),
              tuple([
                tuple([
                  tup_label(label("a"), int(1)),
                  tup_label(label("b"), string("")),
                  tup_label(label("c"), bool(true)),
                ]),
                label("a"),
                empty_hole(),
                label("c"),
              ]),
            )
          )
        )
      )
    ),
    test_case("omit_labels with label not in tuple", `Quick, () =>
      annotated_tree_test(
        {|omit_labels((a=1, b=true, c=3), `d`)|},
        prod([
          tup_label(label("a"), int()),
          tup_label(label("b"), bool()),
          tup_label(label("c"), int()),
        ]),
        ({tag}) =>
        IdTagged.FreshGrammar.(
          Exp.(
            ap(
              Forward,
              var("omit_labels"),
              tuple([
                tuple([
                  tup_label(label("a"), int(1)),
                  tup_label(label("b"), bool(true)),
                  tup_label(label("c"), int(3)),
                ]),
                tag(
                  Marks([
                    UnexpectedLabelSort("d"),
                    InvalidLabel("d", ["a", "b", "c"]),
                  ]),
                  label("d"),
                ),
              ]),
            )
          )
        )
      )
    ),
    test_case("omit_labels with hole in tuple label position", `Quick, () =>
      annotated_tree_test(
        {|omit_labels((?=1, b=true, c=3), `b`, `c`)|},
        prod([tup_label(empty_hole(), int())]),
        _ =>
        IdTagged.FreshGrammar.(
          Exp.(
            ap(
              Forward,
              var("omit_labels"),
              tuple([
                tuple([
                  tup_label(empty_hole(), int(1)),
                  tup_label(label("b"), bool(true)),
                  tup_label(label("c"), int(3)),
                ]),
                label("b"),
                label("c"),
              ]),
            )
          )
        )
      )
    ),
    test_case("omit_labels with a single tuple and no labels", `Quick, () =>
      annotated_tree_test(
        {|omit_labels((1, 2, 3))|}, unknown(Internal), ({tag}) =>
        IdTagged.FreshGrammar.(
          Exp.(
            ap(
              Forward,
              var("omit_labels"),
              tuple([
                tag(Marks([BuiltinError(ArgumentMustBeTuple)]), int(1)),
                tag(Marks([BadLabel(Exp(Exp.int(2)))]), int(2)),
                tag(Marks([BadLabel(Exp(Exp.int(3)))]), int(3)),
              ]),
            )
          )
        )
      )
    ),
    test_case("omit_labels called with single arg", `Quick, () =>
      annotated_tree_test({|omit_labels(1)|}, unknown(Internal), ({tag}) =>
        IdTagged.FreshGrammar.(
          Exp.(
            tag(
              Marks([BuiltinError(AtLeast2Arguments)]),
              ap(Forward, var("omit_labels"), int(1)),
            )
          )
        )
      )
    ),
    test_case("omit_labels with no args", `Quick, () =>
      annotated_tree_test({|omit_labels()|}, unknown(Internal), ({tag}) =>
        IdTagged.FreshGrammar.(
          Exp.(
            tag(
              Marks([BuiltinError(AtLeast2Arguments)]),
              ap(Forward, var("omit_labels"), tuple([])),
            )
          )
        )
      )
    ),
    test_case("omit_labels with first arg unknown type", `Quick, () =>
      annotated_tree_test({|omit_labels(?, `a`)|}, unknown(Internal), _ =>
        IdTagged.FreshGrammar.(
          Exp.(
            ap(
              Forward,
              var("omit_labels"),
              tuple([empty_hole(), label("a")]),
            )
          )
        )
      )
    ),
    test_case("Omit labels with non-labeled elements", `Quick, () =>
      annotated_tree_test(
        {|omit_labels((1, 2, a=3), `a`)|}, prod([int(), int()]), _ =>
        IdTagged.FreshGrammar.(
          Exp.(
            ap(
              Forward,
              var("omit_labels"),
              tuple([
                tuple([int(1), int(2), tup_label(label("a"), int(3))]),
                label("a"),
              ]),
            )
          )
        )
      )
    ),
    fully_consistent_typecheck(
      "omit_labels to singleton unlabeled",
      {|omit_labels((a=1, 2), `a`)|},
      Some(prod([int()])),
    ),
    test_case("omit_labels with deferral as first arg", `Quick, () => {
      annotated_tree_test(
        {|omit_labels(_, `a`, `b`)|},
        arrow(unknown(Internal), unknown(Internal)),
        _ =>
        IdTagged.FreshGrammar.(
          Exp.(
            deferred_ap(
              var("omit_labels"),
              [deferral(InAp), label("a"), label("b")],
            )
          )
        )
      )
    }),
    test_case("omit_labels with deferral in subsequent args", `Quick, () => {
      annotated_tree_test(
        {|omit_labels((a=1, b=true, c=3), `a`, _, `c`)|},
        prod([tup_label(label("b"), bool())]),
        ({tag}) =>
        IdTagged.FreshGrammar.(
          Exp.(
            ap(
              Forward,
              var("omit_labels"),
              tuple([
                tuple([
                  tup_label(label("a"), int(1)),
                  tup_label(label("b"), bool(true)),
                  tup_label(label("c"), int(3)),
                ]),
                label("a"),
                tag(
                  Marks([BadLabel(Exp(Exp.deferral(InAp)))]),
                  deferral(InAp),
                ),
                label("c"),
              ]),
            )
          )
        )
      )
    }),
    test_case("omit_labels with single deferral - arity error", `Quick, () => {
      annotated_tree_test({|omit_labels(_)|}, unknown(Internal), ({tag}) =>
        IdTagged.FreshGrammar.(
          Exp.(
            tag(
              Marks([BuiltinError(AtLeast2Arguments)]),
              deferred_ap(var("omit_labels"), [deferral(InAp)]),
            )
          )
        )
      )
    }),
    test_case("omit_labels with no args - arity error", `Quick, () => {
      annotated_tree_test({|omit_labels()|}, unknown(Internal), ({tag}) =>
        IdTagged.FreshGrammar.(
          Exp.(
            tag(
              Marks([BuiltinError(AtLeast2Arguments)]),
              ap(Forward, var("omit_labels"), tuple([])),
            )
          )
        )
      )
    }),
  ];
};

module OmitAllLabels = {
  let tests = [
    fully_consistent_typecheck(
      "Omit all labels with some labels",
      {|omit_all_labels((a=1, b=2.0, true, d=""))|},
      Some(prod([int(), float(), bool(), string()])),
    ),
    fully_consistent_typecheck(
      "omit_all_labels to singleton",
      {|omit_all_labels((a=1))|},
      Some(prod([int()])),
    ),
    fully_consistent_typecheck(
      "Omit all labels with type alias and autolabels",
      {|type Entry =(name=String, age=Int, quiz1=Int, quiz2=Int, midterm=Int, quiz3=Int, quiz4=Int, final=Int) in
        omit_all_labels(("bob",   12, 8, 9, 77, 7, 9, 87) : Entry)|},
      Some(
        prod([string(), int(), int(), int(), int(), int(), int(), int()]),
      ),
    ),
    test_case("Omit all labels operation with no labels", `Quick, () =>
      annotated_tree_test("omit_all_labels(1, 2)", prod([int(), int()]), _ =>
        IdTagged.FreshGrammar.(
          Exp.(
            ap(Forward, var("omit_all_labels"), tuple([int(1), int(2)]))
          )
        )
      )
    ),
    test_case("Omit all labels applied to non-tuple", `Quick, () =>
      annotated_tree_test("omit_all_labels(1)", unknown(Internal), ({tag}) =>
        IdTagged.FreshGrammar.(
          Exp.(
            tag(
              Marks([BuiltinError(ArgumentMustBeTuple)]),
              ap(Forward, var("omit_all_labels"), int(1)),
            )
          )
        )
      )
    ),
    test_case(
      "Omit all labels operation applied to value with unknown type",
      `Quick,
      () =>
      annotated_tree_test("omit_all_labels(?)", unknown(Internal), _ =>
        IdTagged.FreshGrammar.(
          Exp.(ap(Forward, var("omit_all_labels"), empty_hole()))
        )
      )
    ),
    test_case(
      "Omit all labels operation with hole in tuple label position", `Quick, () =>
      annotated_tree_test(
        "omit_all_labels((?=1, b=2, c=3))", prod([int(), int(), int()]), _ =>
        IdTagged.FreshGrammar.(
          Exp.(
            ap(
              Forward,
              var("omit_all_labels"),
              tuple([
                tup_label(empty_hole(), int(1)),
                tup_label(label("b"), int(2)),
                tup_label(label("c"), int(3)),
              ]),
            )
          )
        )
      )
    ),
  ];
};

/* A parenthesized or folded builtin head must keep its custom statics. */
module CustomStaticsHead = {
  let reports_missing_labels = (name, src) =>
    test_case(
      name,
      `Quick,
      () => {
        let marks =
          List.concat_map(~f=snd, errors(statics(parse_exp(src))));
        let reported =
          List.exists(
            ~f=
              fun
              | Language.Mark.BuiltinError(ToLvsMissingLabelsOnTuple(_)) =>
                true
              | _ => false,
            marks,
          );
        Alcotest.(check(bool))(
          "ToLvsMissingLabelsOnTuple reported",
          true,
          reported,
        );
      },
    );
  let tests = [
    reports_missing_labels("parenthesized to_lvs head", {|(to_lvs)(1)|}),
    reports_missing_labels("folded to_lvs head", {|^^fold(to_lvs)(1)|}),
  ];
};

module FromLvs = {
  let tests = [
    fully_consistent_typecheck(
      "From labeled values with list of tuples",
      {|from_lvs([(label="col", value=3)])|},
      Some(unknown(Internal)),
    ),
    fully_consistent_typecheck(
      "From labeled values with list of tuples and multiple entries",
      {|from_lvs([(label="col1", value=3), (label="col2", value=true)])|},
      Some(unknown(Internal)),
    ),
  ];
};
let tests = [
  ("Statics.Builtins.to_lvs", ToLvsOperation.tests),
  ("Statics.Builtins.project_labels", ProjectLabels.tests),
  ("Statics.Builtins.select_labels", SelectLabels.tests),
  ("Statics.Builtins.group_by_label", GroupByLabel.tests),
  ("Statics.Builtins.omit_labels", OmitLabels.tests),
  ("Statics.Builtins.omit_all_labels", OmitAllLabels.tests),
  ("Statics.Builtins.from_lvs", FromLvs.tests),
  ("Statics.Builtins.custom_statics_head", CustomStaticsHead.tests),
];
