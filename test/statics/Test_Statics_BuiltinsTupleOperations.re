open Test_Statics_Prelude;
open Alcotest;
open FTemp;
open Typ;

/* The type of an entry that takes no label, also where it is `?` */
let no_label = parens;

module ToLvsOperation = {
  let tests = [
    fully_consistent_typecheck(
      "to_lvs operation with elements of the same type",
      "to_lvs((a=1, b=2, c=3, d=4))",
      Some(
        list(
          prod_entries([
            labeled("label", string()),
            labeled("value", int()),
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
          prod_entries([
            labeled("label", string()),
            labeled("value", unknown(Internal)),
          ]),
        ),
      ),
    ),
    test_case("to_lvs operation with missing labels", `Quick, () =>
      annotated_tree_test(
        "to_lvs(1, 2)",
        list(
          prod_entries([
            labeled("label", string()),
            labeled("value", unknown(Internal)),
          ]),
        ),
        FIError.Exp.(
          ap(
            ~ann=
              Some(
                Marks([
                  BuiltinError(
                    ToLvsMissingLabelsOnTuple(
                      Typ.(
                        list(
                          prod_entries([
                            labeled("label", string()),
                            labeled("value", unknown(Internal)),
                          ]),
                        )
                      ),
                    ),
                  ),
                ]),
              ),
            Forward,
            var("to_lvs"),
            tuple([int(1), int(2)]),
          )
        ),
      )
    ),
    test_case("to_lvs operation applied to non-tuple", `Quick, () =>
      annotated_tree_test(
        "to_lvs(1)",
        list(
          prod_entries([
            labeled("label", string()),
            labeled("value", unknown(Internal)),
          ]),
        ),
        FIError.Exp.(
          ap(
            ~ann=
              Some(
                Marks([
                  BuiltinError(
                    ToLvsMissingLabelsOnTuple(
                      Typ.(
                        list(
                          prod_entries([
                            labeled("label", string()),
                            labeled("value", unknown(Internal)),
                          ]),
                        )
                      ),
                    ),
                  ),
                ]),
              ),
            Forward,
            var("to_lvs"),
            int(1),
          )
        ),
      )
    ),
    test_case(
      "to_lvs operation applied to value with unknown type", `Quick, () =>
      annotated_tree_test(
        "to_lvs(?)",
        list(
          prod_entries([
            labeled("label", string()),
            labeled("value", unknown(Internal)),
          ]),
        ),
        FIError.Exp.(ap(Forward, var("to_lvs"), empty_hole())),
      )
    ),
    test_case(
      "to_lvs operation applied to tuple with unknown entry", `Quick, () =>
      annotated_tree_test(
        "to_lvs((?, b=2))",
        list(
          prod_entries([
            labeled("label", string()),
            labeled("value", int()),
          ]),
        ),
        FIError.Exp.(
          ap(
            Forward,
            var("to_lvs"),
            tuple_entries([Unlabeled(empty_hole()), labeled("b", int(2))]),
          )
        ),
      )
    ),
    test_case("to_lvs operation with hole in tuple label position", `Quick, () =>
      annotated_tree_test(
        "to_lvs((?=1, b=2, c=3))",
        list(
          prod_entries([
            labeled("label", string()),
            labeled("value", int()),
          ]),
        ),
        FIError.Exp.(
          ap(
            Forward,
            var("to_lvs"),
            tuple_entries([
              labeled'(FIError.Label.empty_hole(), int(1)),
              labeled("b", int(2)),
              labeled("c", int(3)),
            ]),
          )
        ),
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
        FIError.Exp.(
          ap(
            Forward,
            var("project_labels"),
            tuple([
              tuple_entries([
                labeled("a", int(1)),
                labeled("b", bool(true)),
                labeled("c", float(3.0)),
              ]),
              label_lit("c"),
              label_lit("a"),
              label_lit("c"),
            ]),
          )
        ),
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
        prod([int(), no_label(unknown(Internal)), int()]),
        FIError.Exp.(
          ap(
            Forward,
            var("project_labels"),
            tuple([
              tuple_entries([
                labeled("a", int(1)),
                labeled("b", bool(true)),
                labeled("c", int(3)),
              ]),
              label_lit("a"),
              int(~ann=Some(Marks([BadLabel(Exp(Exp.int(3)))])), 3),
              label_lit("c"),
            ]),
          )
        ),
      )
    ),
    fully_consistent_typecheck(
      "project_labels with holes for labels",
      {|project_labels((a=1, b="", c=true), `a`, ?, `c`)|},
      Some(prod([int(), no_label(unknown(Internal)), bool()])),
    ),
    test_case("project_labels with label not in tuple", `Quick, () =>
      annotated_tree_test(
        {|project_labels((a=1, b=true, c=3), `d`)|},
        prod([no_label(unknown(Internal))]),
        FIError.Exp.(
          ap(
            Forward,
            var("project_labels"),
            tuple([
              tuple_entries([
                labeled("a", int(1)),
                labeled("b", bool(true)),
                labeled("c", int(3)),
              ]),
              label_lit(
                ~ann=Some(Marks([InvalidLabel("d", ["a", "b", "c"])])),
                "d",
              ),
            ]),
          )
        ),
      )
    ),
    test_case("project_labels with a single tuple and no labels", `Quick, () =>
      annotated_tree_test(
        {|project_labels(1, 2, 3)|},
        prod([no_label(unknown(Internal)), no_label(unknown(Internal))]),
        FIError.Exp.(
          ap(
            Forward,
            var("project_labels"),
            tuple([
              int(
                ~ann=Some(Marks([BuiltinError(ArgumentMustBeTuple)])),
                1,
              ),
              int(~ann=Some(Marks([BadLabel(Exp(Exp.int(2)))])), 2),
              int(~ann=Some(Marks([BadLabel(Exp(Exp.int(3)))])), 3),
            ]),
          )
        ),
      )
    ),
    test_case(
      "project_labels with a single tuple in parens and no labels", `Quick, () =>
      annotated_tree_test(
        {|project_labels((1, 2, 3))|},
        unknown(Internal),
        FIError.Exp.(
          ap(
            ~ann=Some(Marks([BuiltinError(AtLeast2Arguments)])),
            Forward,
            var("project_labels"),
            parens(tuple([int(1), int(2), int(3)])),
          )
        ),
      )
    ),
    test_case("project_labels called with single arg", `Quick, () =>
      annotated_tree_test(
        {|project_labels(1)|},
        unknown(Internal),
        FIError.Exp.(
          ap(
            ~ann=Some(Marks([BuiltinError(AtLeast2Arguments)])),
            Forward,
            var("project_labels"),
            int(1),
          )
        ),
      )
    ),
    test_case("project_labels with no args", `Quick, () =>
      annotated_tree_test(
        {|project_labels()|},
        unknown(Internal),
        FIError.Exp.(
          ap(
            ~ann=Some(Marks([BuiltinError(AtLeast2Arguments)])), // Has to be on the ap to show up
            Forward,
            var("project_labels"),
            tuple([]),
          )
        ),
      )
    ),
    test_case("project_labels with first arg unknown type", `Quick, () =>
      annotated_tree_test(
        {|project_labels(?, `a`)|},
        prod([no_label(unknown(Internal))]),
        FIError.Exp.(
          ap(
            Forward,
            var("project_labels"),
            tuple([empty_hole(), label_lit("a")]),
          )
        ),
      )
    ),
    test_case("project_labels with hole in tuple label position", `Quick, () =>
      annotated_tree_test(
        {|project_labels((?=1, b=true, c=3), `b`, `c`)|},
        prod([bool(), int()]),
        FIError.Exp.(
          ap(
            Forward,
            var("project_labels"),
            tuple([
              tuple_entries([
                labeled'(FIError.Label.empty_hole(), int(1)),
                labeled("b", bool(true)),
                labeled("c", int(3)),
              ]),
              label_lit("b"),
              label_lit("c"),
            ]),
          )
        ),
      )
    ),
    test_case("project labels with a single labeled entry", `Quick, () => {
      annotated_tree_test(
        {|project_labels(b=3)|},
        unknown(Internal),
        FIError.Exp.(
          ap(
            ~ann=Some(Marks([BuiltinError(AtLeast2Arguments)])),
            Forward,
            var("project_labels"),
            tuple_entries([
              labeled(
                ~label_ann=Some(Marks([InvalidLabel("b", [])])),
                "b",
                int(3),
              ),
            ]),
          )
        ),
      )
    }),
    test_case("project_labels with deferral as first arg", `Quick, () => {
      annotated_tree_test(
        {|project_labels(_, `a`, `b`)|},
        arrow(unknown(Internal), unknown(Internal)),
        FIError.Exp.(
          deferred_ap(
            var("project_labels"),
            [deferral(InAp), label_lit("a"), label_lit("b")],
          )
        ),
      )
    }),
    test_case("project_labels with deferral in subsequent args", `Quick, () => {
      annotated_tree_test(
        {|project_labels((a=1, b=true, c=3), `a`, _, `c`)|},
        prod([int(), no_label(unknown(Internal)), int()]),
        FIError.Exp.(
          ap(
            Forward,
            var("project_labels"),
            tuple([
              tuple_entries([
                labeled("a", int(1)),
                labeled("b", bool(true)),
                labeled("c", int(3)),
              ]),
              label_lit("a"),
              deferral(
                ~ann=Some(Marks([BadLabel(Exp(Exp.deferral(InAp)))])),
                InAp,
              ),
              label_lit("c"),
            ]),
          )
        ),
      )
    }),
    test_case("project_labels with single deferral - arity error", `Quick, () => {
      annotated_tree_test(
        {|project_labels(_)|},
        unknown(Internal),
        FIError.Exp.(
          deferred_ap(
            ~ann=Some(Marks([BuiltinError(AtLeast2Arguments)])),
            var("project_labels"),
            [deferral(InAp)],
          )
        ),
      )
    }),
  ];
};

module SelectLabels = {
  let tests = [
    test_case("select_labels with appropriate labels", `Quick, () =>
      annotated_tree_test(
        {|select_labels((a=1, b=true, c=3), `a`, `b`)|},
        prod_entries([labeled("a", int()), labeled("b", bool())]),
        FIError.Exp.(
          ap(
            Forward,
            var("select_labels"),
            tuple([
              tuple_entries([
                labeled("a", int(1)),
                labeled("b", bool(true)),
                labeled("c", int(3)),
              ]),
              label_lit("a"),
              label_lit("b"),
            ]),
          )
        ),
      )
    ),
    /* As in a written tuple (2782/F83) */
    test_case(
      "select_labels marks a repeated label each time it is there", `Quick, () =>
      annotated_tree_test(
        {|select_labels((a=1,b=2,c=3), `c`, `a`, `c`)|},
        prod_entries([
          Unlabeled(int()),
          labeled("a", int()),
          Unlabeled(int()),
        ]),
        FIError.Exp.(
          let repeated =
            Some(Marks([DuplicateLabel("c", FTemp.Typ.label("c"))]));
          ap(
            Forward,
            var("select_labels"),
            tuple([
              tuple_entries([
                labeled("a", int(1)),
                labeled("b", int(2)),
                labeled("c", int(3)),
              ]),
              label_lit(~ann=repeated, "c"),
              label_lit("a"),
              label_lit(~ann=repeated, "c"),
            ]),
          )
        ),
      )
    ),
    test_case(
      "select_labels gives no label where a repeated one is of an unknown type",
      `Quick,
      () =>
      annotated_tree_test(
        {|select_labels(?, `a`, `a`)|},
        prod([no_label(unknown(Internal)), no_label(unknown(Internal))]),
        FIError.Exp.(
          let repeated =
            Some(Marks([DuplicateLabel("a", FTemp.Typ.label("a"))]));
          ap(
            Forward,
            var("select_labels"),
            tuple([
              empty_hole(),
              label_lit(~ann=repeated, "a"),
              label_lit(~ann=repeated, "a"),
            ]),
          )
        ),
      )
    ),
    test_case("select_labels with non-label", `Quick, () =>
      annotated_tree_test(
        {|select_labels((a=1, b=true, c=3), `a`, 3, `c`)|},
        prod_entries([
          labeled("a", int()),
          Unlabeled(unknown(Internal)),
          labeled("c", int()),
        ]),
        FIError.Exp.(
          ap(
            Forward,
            var("select_labels"),
            tuple([
              tuple_entries([
                labeled("a", int(1)),
                labeled("b", bool(true)),
                labeled("c", int(3)),
              ]),
              label_lit("a"),
              int(~ann=Some(Marks([BadLabel(Exp(Exp.int(3)))])), 3),
              label_lit("c"),
            ]),
          )
        ),
      )
    ),
    test_case("select_labels with holes for labels", `Quick, () =>
      annotated_tree_test(
        {|select_labels((a=1, b="", c=true), `a`, ?, `c`)|},
        prod_entries([
          labeled("a", int()),
          Unlabeled(unknown(Internal)),
          labeled("c", bool()),
        ]),
        FIError.Exp.(
          ap(
            Forward,
            var("select_labels"),
            tuple([
              tuple_entries([
                labeled("a", int(1)),
                labeled("b", string("")),
                labeled("c", bool(true)),
              ]),
              label_lit("a"),
              empty_hole(),
              label_lit("c"),
            ]),
          )
        ),
      )
    ),
    test_case("select_labels with label not in tuple", `Quick, () =>
      annotated_tree_test(
        {|select_labels((a=1, b=true, c=3), `d`)|},
        unknown(Internal),
        FIError.Exp.(
          ap(
            Forward,
            var("select_labels"),
            tuple([
              tuple_entries([
                labeled("a", int(1)),
                labeled("b", bool(true)),
                labeled("c", int(3)),
              ]),
              label_lit(
                ~ann=Some(Marks([InvalidLabel("d", ["a", "b", "c"])])),
                "d",
              ),
            ]),
          )
        ),
      )
    ),
    test_case("select_labels with a single tuple and no labels", `Quick, () =>
      annotated_tree_test(
        {|select_labels(1, 2, 3)|},
        prod([unknown(Internal), unknown(Internal)]),
        FIError.Exp.(
          ap(
            Forward,
            var("select_labels"),
            tuple([
              int(
                ~ann=Some(Marks([BuiltinError(ArgumentMustBeTuple)])),
                1,
              ),
              int(~ann=Some(Marks([BadLabel(Exp(Exp.int(2)))])), 2),
              int(~ann=Some(Marks([BadLabel(Exp(Exp.int(3)))])), 3),
            ]),
          )
        ),
      )
    ),
    test_case("select_labels called with single arg", `Quick, () =>
      annotated_tree_test(
        {|select_labels(1)|},
        unknown(Internal),
        FIError.Exp.(
          ap(
            ~ann=Some(Marks([BuiltinError(AtLeast2Arguments)])),
            Forward,
            var("select_labels"),
            int(1),
          )
        ),
      )
    ),
    test_case("select_labels with no args", `Quick, () =>
      annotated_tree_test(
        {|select_labels()|},
        unknown(Internal),
        FIError.Exp.(
          ap(
            ~ann=Some(Marks([BuiltinError(AtLeast2Arguments)])),
            Forward,
            var("select_labels"),
            tuple([]),
          )
        ),
      )
    ),
    test_case("select_labels with first arg unknown type", `Quick, () =>
      annotated_tree_test(
        {|select_labels(?, `a`)|},
        prod_entries([labeled("a", unknown(Internal))]),
        FIError.Exp.(
          ap(
            Forward,
            var("select_labels"),
            tuple([empty_hole(), label_lit("a")]),
          )
        ),
      )
    ),
    test_case("select_labels with hole in tuple label position", `Quick, () =>
      annotated_tree_test(
        {|select_labels((?=1, b=true, c=3), `b`, `c`)|},
        prod_entries([labeled("b", bool()), labeled("c", int())]),
        FIError.Exp.(
          ap(
            Forward,
            var("select_labels"),
            tuple([
              tuple_entries([
                labeled'(FIError.Label.empty_hole(), int(1)),
                labeled("b", bool(true)),
                labeled("c", int(3)),
              ]),
              label_lit("b"),
              label_lit("c"),
            ]),
          )
        ),
      )
    ),
    test_case("select_labels with deferral as first arg", `Quick, () => {
      annotated_tree_test(
        {|select_labels(_, `a`, `b`)|},
        arrow(unknown(Internal), unknown(Internal)),
        FIError.Exp.(
          deferred_ap(
            var("select_labels"),
            [deferral(InAp), label_lit("a"), label_lit("b")],
          )
        ),
      )
    }),
    test_case("select_labels with deferral in subsequent args", `Quick, () => {
      annotated_tree_test(
        {|select_labels((a=1, b=true, c=3), `a`, _, `c`)|},
        prod_entries([
          labeled("a", int()),
          Unlabeled(unknown(Internal)),
          labeled("c", int()),
        ]),
        FIError.Exp.(
          ap(
            Forward,
            var("select_labels"),
            tuple([
              tuple_entries([
                labeled("a", int(1)),
                labeled("b", bool(true)),
                labeled("c", int(3)),
              ]),
              label_lit("a"),
              deferral(
                ~ann=Some(Marks([BadLabel(Exp(Exp.deferral(InAp)))])),
                InAp,
              ),
              label_lit("c"),
            ]),
          )
        ),
      )
    }),
    test_case("select_labels with single deferral - arity error", `Quick, () => {
      annotated_tree_test(
        {|select_labels(_)|},
        unknown(Internal),
        FIError.Exp.(
          deferred_ap(
            ~ann=Some(Marks([BuiltinError(AtLeast2Arguments)])),
            var("select_labels"),
            [deferral(InAp)],
          )
        ),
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
        FIError.Exp.(
          ap(
            Forward,
            var("group_by_label"),
            tuple([
              list_lit(
                ~ty=FIError.Typ.unknown(SynSwitch),
                [
                  tuple_entries([
                    labeled("a", string("hello")),
                    labeled("b", int(3)),
                  ]),
                ],
              ),
              label_lit(
                ~ann=Some(Marks([InvalidLabel("c", ["a", "b"])])),
                "c",
              ),
            ]),
          )
        ),
      )
    ),
    test_case("group_by_label with non-string pivot field", `Quick, () =>
      annotated_tree_test(
        {|group_by_label([(a=1, b=3)], `a`)|},
        unknown(Internal),
        FIError.Exp.(
          ap(
            Forward,
            var("group_by_label"),
            tuple([
              list_lit(
                ~ty=FIError.Typ.unknown(SynSwitch),
                [
                  tuple_entries([
                    labeled("a", int(1)),
                    labeled("b", int(3)),
                  ]),
                ],
              ),
              label_lit(
                ~ann=
                  Some(
                    Marks([BuiltinError(PivotLabelIsNotString(Typ.int()))]),
                  ),
                "a",
              ),
            ]),
          )
        ),
      )
    ),
    test_case("group_by_label with non-label second argument", `Quick, () =>
      annotated_tree_test(
        {|group_by_label([(a="hello", b=3)], 5)|},
        unknown(Internal),
        FIError.Exp.(
          ap(
            Forward,
            var("group_by_label"),
            tuple([
              list_lit(
                ~ty=FIError.Typ.unknown(SynSwitch),
                [
                  tuple_entries([
                    labeled("a", string("hello")),
                    labeled("b", int(3)),
                  ]),
                ],
              ),
              int(~ann=Some(Marks([BadLabel(Exp(Exp.int(5)))])), 5),
            ]),
          )
        ),
      )
    ),
    test_case("group_by_label with non-list first argument", `Quick, () =>
      annotated_tree_test(
        {|group_by_label(5, `a`)|},
        unknown(Internal),
        FIError.Exp.(
          ap(
            Forward,
            var("group_by_label"),
            tuple([
              int(
                ~ann=
                  Some(Marks([BuiltinError(ArgumentMustBeListOfTuples)])),
                5,
              ),
              label_lit("a"),
            ]),
          )
        ),
      )
    ),
    test_case("group_by_label with extra arguments", `Quick, () =>
      annotated_tree_test(
        {|group_by_label([(a="hello", b=3)], `a`, `b`)|},
        unknown(Internal),
        FIError.Exp.(
          ap(
            ~ann=Some(Marks([BuiltinError(Exactly2Arguments)])),
            Forward,
            var("group_by_label"),
            tuple([
              list_lit(
                ~ty=FIError.Typ.unknown(SynSwitch),
                [
                  tuple_entries([
                    labeled("a", string("hello")),
                    labeled("b", int(3)),
                  ]),
                ],
              ),
              label_lit(~ann=Some(Marks([UnexpectedLabelSort("a")])), "a"),
              label_lit(~ann=Some(Marks([UnexpectedLabelSort("b")])), "b"),
            ]),
          )
        ),
      )
    ),
    test_case("group_by_label with labeled arguments", `Quick, () =>
      annotated_tree_test(
        {|group_by_label(table=[(kind="x", n=1)], key=`kind`)|},
        unknown(Internal),
        FIError.Exp.(
          ap(
            Forward,
            var("group_by_label"),
            tuple_entries([
              labeled(
                ~label_ann=Some(Marks([InvalidLabel("table", [])])),
                "table",
                list_lit(
                  ~ty=FIError.Typ.unknown(SynSwitch),
                  [
                    tuple_entries([
                      labeled("kind", string("x")),
                      labeled("n", int(1)),
                    ]),
                  ],
                ),
              ),
              labeled(
                ~label_ann=Some(Marks([InvalidLabel("key", [])])),
                "key",
                label_lit("kind"),
              ),
            ]),
          )
        ),
      )
    ),
    test_case("group_by_label with hole in tuple label position", `Quick, () =>
      annotated_tree_test(
        {|group_by_label([(a="hello", ?=3, c=4)], `a`)|},
        unknown(Internal),
        FIError.Exp.(
          ap(
            Forward,
            var("group_by_label"),
            tuple([
              list_lit(
                ~ty=FIError.Typ.unknown(SynSwitch),
                [
                  tuple_entries([
                    labeled("a", string("hello")),
                    labeled'(FIError.Label.empty_hole(), int(3)),
                    labeled("c", int(4)),
                  ]),
                ],
              ),
              label_lit("a"),
            ]),
          )
        ),
      )
    ),
    test_case("primitive pivot with unknown type in first arg", `Quick, () =>
      annotated_tree_test(
        {|group_by_label(?, `a`)|},
        unknown(Internal),
        FIError.Exp.(
          ap(
            Forward,
            var("group_by_label"),
            tuple([empty_hole(), label_lit("a")]),
          )
        ),
      )
    ),
    test_case("primitive pivot with unknown type inside list", `Quick, () =>
      annotated_tree_test(
        {|group_by_label([(a="hello", b=3):?], `b`)|},
        unknown(Internal),
        FIError.(
          Exp.(
            ap(
              Forward,
              var("group_by_label"),
              tuple([
                list_lit(
                  ~ty=FIError.Typ.unknown(SynSwitch),
                  [
                    asc(
                      tuple_entries([
                        labeled("a", string("hello")),
                        labeled("b", int(3)),
                      ]),
                      Typ.unknown(Internal),
                    ),
                  ],
                ),
                label_lit("b"),
              ]),
            )
          )
        ),
      )
    ),
    test_case(
      "primitive pivot with ascription to unknown in label position",
      `Quick,
      () =>
      annotated_tree_test(
        {|group_by_label([(a="hello", b=3)], `a` : ?)|},
        unknown(Internal),
        FIError.(
          Exp.(
            ap(
              Forward,
              var("group_by_label"),
              tuple([
                list_lit(
                  ~ty=FIError.Typ.unknown(SynSwitch),
                  [
                    tuple_entries([
                      labeled("a", string("hello")),
                      labeled("b", int(3)),
                    ]),
                  ],
                ),
                asc(
                  ~ann=
                    Some(
                      Marks([
                        BadLabel(
                          Exp(
                            FTemp.(
                              Exp.(
                                asc(label_lit("a"), Typ.unknown(Internal))
                              )
                            ),
                          ),
                        ),
                      ]),
                    ),
                  label_lit(
                    ~ann=Some(Marks([UnexpectedLabelSort("a")])),
                    "a",
                  ),
                  Typ.unknown(Internal),
                ),
              ]),
            )
          )
        ),
      )
    ),
    test_case(
      "A call with a deferred label still checks the argument supplied",
      `Quick,
      () => {
        open Language;
        let mark =
          Alcotest.testable(Fmt.using(Mark.show, Fmt.string), equal_mark);
        let marks = (f, arg, expected) => {
          let text = f ++ "(" ++ arg ++ ", _)";
          let call = parse_exp(text);
          switch (call.term) {
          | DeferredAp(_, [first, _]) =>
            let id = Exp.rep_id(TupleEntry.value(first));
            let info =
              Option.value_exn(Statics.Map.lookup_exp(id, statics(call)));
            check(Alcotest.list(mark), text, expected, info.marks);
          /* Every program constructed above parses as a deferred application. */
          | _ => fail("expected a deferred call")
          };
        };
        let no_table = [Mark.BuiltinError(ArgumentMustBeListOfTuples)];
        marks("group_by_label", "5", no_table);
        marks("group_by_label", "[5]", no_table);
        marks("group_by_label", "?", []);
        marks("group_by_label", {|[(k="x", n=1)]|}, []);
        List.iter(
          ["project_labels", "select_labels", "omit_labels"],
          ~f=f => {
            marks(f, "5", [Mark.BuiltinError(ArgumentMustBeTuple)]);
            marks(f, "?", []);
            marks(f, {|(k="x", n=1)|}, []);
          },
        );
        let label_marks = (text, idx, expected) => {
          let call = parse_exp(text);
          switch (call.term) {
          | DeferredAp(_, entries) =>
            let arg = List.nth_exn(entries, idx) |> TupleEntry.value;
            let info =
              Option.value_exn(
                Statics.Map.lookup_exp(Exp.rep_id(arg), statics(call)),
              );
            check(Alcotest.list(mark), text, expected, info.marks);
          /* Every test case below parses as a deferred application. */
          | _ => fail("expected a deferred call")
          };
        };
        List.iter(
          ["project_labels", "select_labels", "omit_labels"],
          ~f=f => {
            label_marks(
              f ++ {|((k="x", n=1), `z`, _)|},
              1,
              [Mark.InvalidLabel("z", ["k", "n"])],
            );
            label_marks(f ++ {|(_, `z`)|}, 1, []);
          },
        );
        let dup_k = [Mark.DuplicateLabel("k", Typ.temp(Label("k")))];
        label_marks({|select_labels(_, `k`, `k`)|}, 1, dup_k);
        label_marks({|select_labels(_, `k`, `k`)|}, 2, dup_k);
        label_marks({|select_labels((k="x", n=1), `k`, `k`, _)|}, 1, dup_k);
        label_marks({|select_labels((k="x", n=1), `k`, `k`, _)|}, 2, dup_k);
      },
    ),
    test_case("group_by_label with single deferral - arity error", `Quick, () => {
      annotated_tree_test(
        {|group_by_label(_)|},
        unknown(Internal),
        FIError.Exp.(
          deferred_ap(
            ~ann=Some(Marks([BuiltinError(Exactly2Arguments)])),
            var("group_by_label"),
            [deferral(InAp)],
          )
        ),
      )
    }),
    test_case("group_by_label with three deferrals - arity error", `Quick, () => {
      annotated_tree_test(
        {|group_by_label(_, _, _)|},
        unknown(Internal),
        FIError.Exp.(
          deferred_ap(
            ~ann=Some(Marks([BuiltinError(Exactly2Arguments)])),
            var("group_by_label"),
            [deferral(InAp), deferral(InAp), deferral(InAp)],
          )
        ),
      )
    }),
  ];
};

module OmitLabels = {
  let tests = [
    test_case("omit_labels with appropriate labels", `Quick, () =>
      annotated_tree_test(
        {|omit_labels((a=1, b=true, c=3), `a`, `b`)|},
        prod_entries([labeled("c", int())]),
        FIError.Exp.(
          ap(
            Forward,
            var("omit_labels"),
            tuple([
              tuple_entries([
                labeled("a", int(1)),
                labeled("b", bool(true)),
                labeled("c", int(3)),
              ]),
              label_lit("a"),
              label_lit("b"),
            ]),
          )
        ),
      )
    ),
    test_case("omit_labels with non-label", `Quick, () =>
      annotated_tree_test(
        {|omit_labels((a=1, b=true, c=3), `a`, 3, `c`)|},
        prod_entries([labeled("b", bool())]),
        FIError.Exp.(
          ap(
            Forward,
            var("omit_labels"),
            tuple([
              tuple_entries([
                labeled("a", int(1)),
                labeled("b", bool(true)),
                labeled("c", int(3)),
              ]),
              label_lit("a"),
              int(~ann=Some(Marks([BadLabel(Exp(Exp.int(3)))])), 3),
              label_lit("c"),
            ]),
          )
        ),
      )
    ),
    test_case("omit_labels with holes for labels to omit", `Quick, () =>
      annotated_tree_test(
        {|omit_labels((a=1, b="", c=true), `a`, ?, `c`)|},
        unknown(Internal),
        FIError.Exp.(
          ap(
            Forward,
            var("omit_labels"),
            tuple([
              tuple_entries([
                labeled("a", int(1)),
                labeled("b", string("")),
                labeled("c", bool(true)),
              ]),
              label_lit("a"),
              empty_hole(),
              label_lit("c"),
            ]),
          )
        ),
      )
    ),
    test_case("omit_labels with label not in tuple", `Quick, () =>
      annotated_tree_test(
        {|omit_labels((a=1, b=true, c=3), `d`)|},
        prod_entries([
          labeled("a", int()),
          labeled("b", bool()),
          labeled("c", int()),
        ]),
        FIError.Exp.(
          ap(
            Forward,
            var("omit_labels"),
            tuple([
              tuple_entries([
                labeled("a", int(1)),
                labeled("b", bool(true)),
                labeled("c", int(3)),
              ]),
              label_lit(
                ~ann=Some(Marks([InvalidLabel("d", ["a", "b", "c"])])),
                "d",
              ),
            ]),
          )
        ),
      )
    ),
    test_case("omit_labels with hole in tuple label position", `Quick, () =>
      annotated_tree_test(
        {|omit_labels((?=1, b=true, c=3), `b`, `c`)|},
        prod_entries([labeled'(Label.empty_hole(), int())]),
        FIError.Exp.(
          ap(
            Forward,
            var("omit_labels"),
            tuple([
              tuple_entries([
                labeled'(FIError.Label.empty_hole(), int(1)),
                labeled("b", bool(true)),
                labeled("c", int(3)),
              ]),
              label_lit("b"),
              label_lit("c"),
            ]),
          )
        ),
      )
    ),
    test_case("omit_labels with a single tuple and no labels", `Quick, () =>
      annotated_tree_test(
        {|omit_labels((1, 2, 3))|},
        unknown(Internal),
        FIError.Exp.(
          ap(
            Forward,
            var("omit_labels"),
            tuple([
              int(
                ~ann=Some(Marks([BuiltinError(ArgumentMustBeTuple)])),
                1,
              ),
              int(~ann=Some(Marks([BadLabel(Exp(Exp.int(2)))])), 2),
              int(~ann=Some(Marks([BadLabel(Exp(Exp.int(3)))])), 3),
            ]),
          )
        ),
      )
    ),
    test_case("omit_labels called with single arg", `Quick, () =>
      annotated_tree_test(
        {|omit_labels(1)|},
        unknown(Internal),
        FIError.Exp.(
          ap(
            ~ann=Some(Marks([BuiltinError(AtLeast2Arguments)])),
            Forward,
            var("omit_labels"),
            int(1),
          )
        ),
      )
    ),
    test_case("omit_labels with no args", `Quick, () =>
      annotated_tree_test(
        {|omit_labels()|},
        unknown(Internal),
        FIError.Exp.(
          ap(
            ~ann=Some(Marks([BuiltinError(AtLeast2Arguments)])),
            Forward,
            var("omit_labels"),
            tuple([]),
          )
        ),
      )
    ),
    test_case("omit_labels with first arg unknown type", `Quick, () =>
      annotated_tree_test(
        {|omit_labels(?, `a`)|},
        unknown(Internal),
        FIError.Exp.(
          ap(
            Forward,
            var("omit_labels"),
            tuple([empty_hole(), label_lit("a")]),
          )
        ),
      )
    ),
    test_case("Omit labels with non-labeled elements", `Quick, () =>
      annotated_tree_test(
        {|omit_labels((1, 2, a=3), `a`)|},
        prod([int(), int()]),
        FIError.Exp.(
          ap(
            Forward,
            var("omit_labels"),
            tuple([
              tuple_entries([
                Unlabeled(int(1)),
                Unlabeled(int(2)),
                labeled("a", int(3)),
              ]),
              label_lit("a"),
            ]),
          )
        ),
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
        FIError.Exp.(
          deferred_ap(
            var("omit_labels"),
            [deferral(InAp), label_lit("a"), label_lit("b")],
          )
        ),
      )
    }),
    test_case("omit_labels with deferral in subsequent args", `Quick, () => {
      annotated_tree_test(
        {|omit_labels((a=1, b=true, c=3), `a`, _, `c`)|},
        prod_entries([labeled("b", bool())]),
        FIError.Exp.(
          ap(
            Forward,
            var("omit_labels"),
            tuple([
              tuple_entries([
                labeled("a", int(1)),
                labeled("b", bool(true)),
                labeled("c", int(3)),
              ]),
              label_lit("a"),
              deferral(
                ~ann=Some(Marks([BadLabel(Exp(Exp.deferral(InAp)))])),
                InAp,
              ),
              label_lit("c"),
            ]),
          )
        ),
      )
    }),
    test_case("omit_labels with single deferral - arity error", `Quick, () => {
      annotated_tree_test(
        {|omit_labels(_)|},
        unknown(Internal),
        FIError.Exp.(
          deferred_ap(
            ~ann=Some(Marks([BuiltinError(AtLeast2Arguments)])),
            var("omit_labels"),
            [deferral(InAp)],
          )
        ),
      )
    }),
    test_case("omit_labels with no args - arity error", `Quick, () => {
      annotated_tree_test(
        {|omit_labels()|},
        unknown(Internal),
        FIError.Exp.(
          ap(
            ~ann=Some(Marks([BuiltinError(AtLeast2Arguments)])),
            Forward,
            var("omit_labels"),
            tuple([]),
          )
        ),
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
      "omit_all_labels drops a labeled singleton argument's label",
      {|omit_all_labels(x=(a=1))|},
      Some(prod([prod_entries([labeled("a", int())])])),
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
      annotated_tree_test(
        "omit_all_labels(1, 2)",
        prod([int(), int()]),
        FIError.Exp.(
          ap(Forward, var("omit_all_labels"), tuple([int(1), int(2)]))
        ),
      )
    ),
    test_case("Omit all labels applied to non-tuple", `Quick, () =>
      annotated_tree_test(
        "omit_all_labels(1)",
        unknown(Internal),
        FIError.Exp.(
          ap(
            ~ann=Some(Marks([BuiltinError(ArgumentMustBeTuple)])),
            Forward,
            var("omit_all_labels"),
            int(1),
          )
        ),
      )
    ),
    test_case(
      "Omit all labels operation applied to value with unknown type",
      `Quick,
      () =>
      annotated_tree_test(
        "omit_all_labels(?)",
        unknown(Internal),
        FIError.Exp.(ap(Forward, var("omit_all_labels"), empty_hole())),
      )
    ),
    test_case(
      "Omit all labels operation with hole in tuple label position", `Quick, () =>
      annotated_tree_test(
        "omit_all_labels((?=1, b=2, c=3))",
        prod([int(), int(), int()]),
        FIError.Exp.(
          ap(
            Forward,
            var("omit_all_labels"),
            tuple_entries([
              labeled'(FIError.Label.empty_hole(), int(1)),
              labeled("b", int(2)),
              labeled("c", int(3)),
            ]),
          )
        ),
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
/* The builtins that take several arguments read them by position: a
   written label on one is reported on the label, in both an application
   and a deferred one */
module PositionalArguments = {
  let reports = (program, expected) =>
    check(
      Alcotest.list(Alcotest.string),
      program,
      expected,
      messages(statics(parse_exp(program))),
    );
  let unexpected = l =>
    "Unexpected label " ++ l ++ "; no labels were expected";

  let tests =
    List.concat_map(
      ["select_labels", "project_labels", "omit_labels"], ~f=name =>
      [
        test_case(name ++ " reports a named argument's label", `Quick, () =>
          List.iter(
            [
              ("tup=(a=1, b=2), `a`", "tup"),
              ("(a=1, b=2), lab=`a`", "lab"),
              ("tup=_, `a`", "tup"),
              ("_, lab=`a`", "lab"),
            ],
            ~f=((args, label)) =>
            reports(name ++ "(" ++ args ++ ")", [unexpected(label)])
          )
        ),
        test_case(name ++ " accepts explicit positional arguments", `Quick, () =>
          List.iter(
            ["(a=1, b=2), `a`", "_=(a=1, b=2), _=`a`", "_, `a`"], ~f=args =>
            reports(name ++ "(" ++ args ++ ")", [])
          )
        ),
      ]
    )
    @ [
      /* A stuck call keeps the builtin value as its head, and the result
         pane checks it again (#3289) */
      test_case(
        "A builtin value at the head gets the builtin's statics",
        `Quick,
        () => {
          let call = args =>
            messages(
              statics(
                Language.IdTagged.FreshGrammar.Exp.(
                  ap(Forward, builtin_fun("project_labels"), tuple(args))
                ),
              ),
            );
          check(
            Alcotest.list(Alcotest.string),
            "a backtick label argument is a label",
            [],
            Language.IdTagged.FreshGrammar.Exp.(
              call([
                tuple_entries([
                  labeled("a", int(1)),
                  labeled("b", int(2)),
                ]),
                label_lit("a"),
                empty_hole(),
              ])
            ),
          );
          check(
            Alcotest.list(Alcotest.string),
            "a named argument's label is reported",
            [unexpected("tup")],
            Language.IdTagged.FreshGrammar.Exp.(
              messages(
                statics(
                  ap(
                    Forward,
                    builtin_fun("project_labels"),
                    tuple_entries([
                      labeled(
                        "tup",
                        tuple_entries([labeled("a", int(1))]),
                      ),
                      Language.Grammar.Unlabeled(label_lit("a")),
                    ]),
                  ),
                ),
              )
            ),
          );
        },
      ),
      /* The arguments' info, which the builtin rewrites, is also the info
         at their `=` tiles */
      test_case(
        "An explicitly positional argument's = has the arguments' info",
        `Quick,
        () =>
        List.iter(
          [
            "project_labels(_=(a=1, b=2), _=`a`)",
            "group_by_label(_=[(a=\"x\", b=1)], _=`a`)",
          ],
          ~f=program => {
            let map = statics(parse_exp(program));
            let args =
              info_where(
                map,
                fun
                | Tuple([Labeled(_, { term: ExplicitNonlabel, _ }, _), _]) =>
                  true
                | _ => false,
              );
            let entries =
              switch (args.user_term.term) {
              | Tuple(entries) => entries
              | _ => fail("the arguments are not a tuple")
              };
            let info_at = id =>
              switch (Language.Statics.Map.lookup(id, map)) {
              | Some(info) => info
              | None => fail("no info")
              };
            let args_info = info_at(Language.Exp.rep_id(args.user_term));
            List.iter(Language.TupleEntry.eq_ids(entries), ~f=id =>
              check(
                Alcotest.bool,
                program,
                true,
                phys_equal(args_info, info_at(id)),
              )
            );
          },
        )
      ),
      test_case("group_by_label reports a named argument's label", `Quick, () =>
        reports(
          "group_by_label([(a=\"x\", b=1)], pivot=`a`)",
          [unexpected("pivot")],
        )
      ),
      test_case(
        "A deferred group_by_label reports each named argument's label",
        `Quick,
        () =>
        reports(
          "group_by_label(table=_, pivot=`a`)",
          [unexpected("pivot"), unexpected("table")],
        )
      ),
      /* group_by_label's argument type is a product, so the general label
         check marks its labels already (2782/F40) */
      test_case("A deferred group_by_label marks each label once", `Quick, () =>
        check(
          Alcotest.list(Alcotest.int),
          "marks on each marked node",
          [1, 1],
          marked(statics(parse_exp("group_by_label(table=_, pivot=`a`)")))
          |> List.map(~f=info => List.length(Language.Info.marks_of(info))),
        )
      ),
      test_case(
        "A deferred group_by_label marks each label as unexpected", `Quick, () =>
        check(
          Alcotest.list(
            Alcotest.testable(
              Fmt.using(Language.Mark.show, Fmt.string),
              equal_mark,
            ),
          ),
          "marks",
          [InvalidLabel("pivot", []), InvalidLabel("table", [])],
          marked(statics(parse_exp("group_by_label(table=_, pivot=`a`)")))
          |> List.concat_map(~f=Language.Info.marks_of)
          |> List.sort(~compare=(a, b) =>
               String.compare(Language.Mark.show(a), Language.Mark.show(b))
             ),
        )
      ),
      test_case(
        "Repeated argument labels are each marked once, in part too",
        `Quick,
        () =>
        List.iter(
          [
            "select_labels",
            "project_labels",
            "omit_labels",
            "group_by_label",
          ],
          ~f=name =>
          List.iter(["?", "_"], ~f=data =>
            reports(
              Printf.sprintf("%s(tup=%s, tup=`a`)", name, data),
              [unexpected("tup"), unexpected("tup")],
            )
          )
        )
      ),
      test_case("An unknown argument label is not reported", `Quick, () =>
        List.iter(
          ["project_labels(?=(a=1), `a`)", "project_labels(?=_, `a`)"],
          ~f=program =>
          reports(program, [])
        )
      ),
      test_case(
        "A builtin value at the head of a deferred call gets the builtin's statics",
        `Quick,
        () =>
        check(
          Alcotest.list(Alcotest.string),
          "reported as for the written call",
          messages(statics(parse_exp("project_labels(tup=(a=1), _)"))),
          Language.IdTagged.FreshGrammar.Exp.(
            messages(
              statics(
                Language.IdTagged.fresh(
                  Language.Grammar.DeferredAp(
                    builtin_fun("project_labels"),
                    [
                      labeled("tup", tuple_entries([labeled("a", int(1))])),
                      Language.Grammar.Unlabeled(deferral(InAp)),
                    ],
                  ),
                ),
              ),
            )
          ),
        )
      ),
      test_case("to_lvs takes a labeled singleton tuple", `Quick, () =>
        List.iter(["to_lvs(x=(a=1))", "to_lvs(a=_)"], ~f=program =>
          reports(program, [])
        )
      ),
      test_case("omit_all_labels takes a labeled singleton tuple", `Quick, () =>
        List.iter(
          ["omit_all_labels(x=(a=1))", "omit_all_labels(x=_)"], ~f=program =>
          reports(program, [])
        )
      ),
    ];
};
/* A label hole may be filled with any label the tuple has, so nothing is known
   of what is left. */
module OmitHole = {
  let tests = [
    test_case("omit_labels with a hole has no known type", `Quick, () =>
      List.iter(
        [
          "omit_labels((a=1, b=2), ?).a",
          "omit_labels((a=1, b=2), `a`, ?).b",
          "case omit_labels((a=1, b=2), ?) | (a=x, b=y) => x | _ => 0 end",
        ],
        ~f=program =>
        check(
          Alcotest.list(Alcotest.string),
          program,
          [],
          messages(statics(parse_exp(program))),
        )
      )
    ),
  ];
};

/* The builtins unroll the type of a record that refers to itself. */
module RecursiveRecords = {
  open Test_Evaluator_Prelude;
  let tests =
    List.map(
      [
        ("omit_all_labels(r)", {|("k", [])|}),
        ("to_lvs(select_labels(r, `a`))", {|[(label="a", value="k")]|}),
        ("to_lvs(r)", {|[(label="a", value="k"), (label="b", value=[])]|}),
        ("omit_labels(r, `a`)", "(b=[])"),
        ("select_labels(r, `a`)", {|(a="k")|}),
        ("project_labels(r, `a`)", {|(_="k")|}),
        ("group_by_label([r], `a`)", "(k=[(b=[])])"),
      ],
      ~f=((call, expected)) =>
      test_case(
        call ++ " on a recursive record",
        `Quick,
        () => {
          let program =
            {|type T = (a=String, b=[T]) in let r : T = (a="k", b=[]) in |}
            ++ call;
          check(
            Alcotest.list(Alcotest.string),
            program,
            [],
            messages(statics(parse_exp(program))),
          );
          parse_and_evaluate_test(expected, program);
        },
      )
    );
};

/* A label that statics marks as a bad one is not used when the call runs: it
   stays stuck, whether applied in full or in part. */
module MalformedLabels = {
  open Test_Evaluator_Prelude;
  let is_stuck = program =>
    switch (parse_and_evaluate(program).term) {
    | Ap(_) => true
    /* A stuck call is still a call. Any other term is something the builtin
       returned. */
    | _ => false
    };
  let tests =
    List.map(
      [
        ("project_labels", {|(a="x", b=2)|}, {|(_="x")|}),
        ("select_labels", {|(a="x", b=2)|}, {|(a="x")|}),
        ("omit_labels", {|(a="x", b=2, c=3)|}, "(b=2, c=3)"),
        ("group_by_label", {|[(a="x", b=2, c=3)]|}, "(x=[(b=2, c=3)])"),
      ],
      ~f=((name, data, result)) =>
      test_case(
        name ++ " does not use a malformed label",
        `Quick,
        () => {
          let full = label => name ++ "(" ++ data ++ ", " ++ label ++ ")";
          let partial = label =>
            name ++ "(_, " ++ label ++ ")(" ++ data ++ ")";
          List.iter(
            [full, partial],
            ~f=call => {
              parse_and_evaluate_test(result, call("`a`"));
              List.iter(["(`a`)", "((`a`))", "(`a` : ?)"], ~f=label =>
                check(
                  Alcotest.bool,
                  call(label) ++ " is stuck",
                  true,
                  is_stuck(call(label)),
                )
              );
            },
          );
          /* A `_` in a label's place is filled by a later argument. */
          parse_and_evaluate_test(result, full("_") ++ "(`a`)");
        },
      )
    );
};
let tests = [
  ("Statics.Builtins.positional_arguments", PositionalArguments.tests),
  ("Statics.Builtins.to_lvs", ToLvsOperation.tests),
  ("Statics.Builtins.project_labels", ProjectLabels.tests),
  ("Statics.Builtins.select_labels", SelectLabels.tests),
  ("Statics.Builtins.group_by_label", GroupByLabel.tests),
  ("Statics.Builtins.omit_labels", OmitLabels.tests),
  ("Statics.Builtins.omit_all_labels", OmitAllLabels.tests),
  ("Statics.Builtins.from_lvs", FromLvs.tests),
  ("Statics.Builtins.custom_statics_head", CustomStaticsHead.tests),
  ("Statics.Builtins.omit_labels_hole", OmitHole.tests),
  ("Statics.Builtins.recursive_records", RecursiveRecords.tests),
  ("Statics.Builtins.malformed_labels", MalformedLabels.tests),
];
