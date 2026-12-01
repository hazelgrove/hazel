open Test_Statics_Prelude;
open Alcotest;
open FTemp;
open Typ;

module ToLvsOperation = {
  let tests = [
    fully_consistent_typecheck(
      "to_lvs operation with elements of the same type",
      "to_lvs((a=1, b=2, c=3, d=4))",
      Some(
        list(
          prod_entries([
            labeled(Language.LabelName.of_literal("label"), string()),
            labeled(Language.LabelName.of_literal("value"), int()),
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
            labeled(Language.LabelName.of_literal("label"), string()),
            labeled(
              Language.LabelName.of_literal("value"),
              unknown(Internal),
            ),
          ]),
        ),
      ),
    ),
    test_case("to_lvs operation with missing labels", `Quick, () =>
      annotated_tree_test(
        "to_lvs(1, 2)",
        list(
          prod_entries([
            labeled(Language.LabelName.of_literal("label"), string()),
            labeled(
              Language.LabelName.of_literal("value"),
              unknown(Internal),
            ),
          ]),
        ),
        FIError.Exp.(
          ap(
            ~ann=
              Some(
                Marks([
                  BuiltinError(
                    ToLvsMissingLabelsOnTuple(
                      computed(
                        Typ.(
                          list(
                            prod_entries([
                              labeled(
                                Language.LabelName.of_literal("label"),
                                string(),
                              ),
                              labeled(
                                Language.LabelName.of_literal("value"),
                                unknown(Internal),
                              ),
                            ]),
                          )
                        ),
                      ),
                    ),
                  ),
                ]),
              ),
            Forward,
            var(Language.Var.of_literal("to_lvs")),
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
            labeled(Language.LabelName.of_literal("label"), string()),
            labeled(
              Language.LabelName.of_literal("value"),
              unknown(Internal),
            ),
          ]),
        ),
        FIError.Exp.(
          ap(
            ~ann=
              Some(
                Marks([
                  BuiltinError(
                    ToLvsMissingLabelsOnTuple(
                      computed(
                        Typ.(
                          list(
                            prod_entries([
                              labeled(
                                Language.LabelName.of_literal("label"),
                                string(),
                              ),
                              labeled(
                                Language.LabelName.of_literal("value"),
                                unknown(Internal),
                              ),
                            ]),
                          )
                        ),
                      ),
                    ),
                  ),
                ]),
              ),
            Forward,
            var(Language.Var.of_literal("to_lvs")),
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
            labeled(Language.LabelName.of_literal("label"), string()),
            labeled(
              Language.LabelName.of_literal("value"),
              unknown(Internal),
            ),
          ]),
        ),
        FIError.Exp.(
          ap(Forward, var(Language.Var.of_literal("to_lvs")), empty_hole())
        ),
      )
    ),
    test_case(
      "to_lvs operation applied to tuple with unknown entry", `Quick, () =>
      annotated_tree_test(
        "to_lvs((?, b=2))",
        list(
          prod_entries([
            labeled(Language.LabelName.of_literal("label"), string()),
            labeled(Language.LabelName.of_literal("value"), int()),
          ]),
        ),
        FIError.Exp.(
          ap(
            Forward,
            var(Language.Var.of_literal("to_lvs")),
            tuple_entries([
              Unlabeled(empty_hole()),
              labeled(Language.LabelName.of_literal("b"), int(2)),
            ]),
          )
        ),
      )
    ),
    test_case("to_lvs operation with hole in tuple label position", `Quick, () =>
      annotated_tree_test(
        "to_lvs((?=1, b=2, c=3))",
        list(
          prod_entries([
            labeled(Language.LabelName.of_literal("label"), string()),
            labeled(Language.LabelName.of_literal("value"), int()),
          ]),
        ),
        FIError.Exp.(
          ap(
            Forward,
            var(Language.Var.of_literal("to_lvs")),
            tuple_entries([
              labeled'(FIError.Label.empty_hole(), int(1)),
              labeled(Language.LabelName.of_literal("b"), int(2)),
              labeled(Language.LabelName.of_literal("c"), int(3)),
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
            var(Language.Var.of_literal("project_labels")),
            tuple([
              tuple_entries([
                labeled(Language.LabelName.of_literal("a"), int(1)),
                labeled(Language.LabelName.of_literal("b"), bool(true)),
                labeled(Language.LabelName.of_literal("c"), float(3.0)),
              ]),
              label_lit(Language.LabelName.of_literal("c")),
              label_lit(Language.LabelName.of_literal("a")),
              label_lit(Language.LabelName.of_literal("c")),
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
        prod([int(), unknown(Internal), int()]),
        FIError.Exp.(
          ap(
            Forward,
            var(Language.Var.of_literal("project_labels")),
            tuple([
              tuple_entries([
                labeled(Language.LabelName.of_literal("a"), int(1)),
                labeled(Language.LabelName.of_literal("b"), bool(true)),
                labeled(Language.LabelName.of_literal("c"), int(3)),
              ]),
              label_lit(Language.LabelName.of_literal("a")),
              int(
                ~ann=
                  Some(
                    Marks([
                      BadLabel(
                        Exp(
                          Language.Readback.exp(Exp.int(3))
                          |> Option.value_exn,
                        ),
                      ),
                    ]),
                  ),
                3,
              ),
              label_lit(Language.LabelName.of_literal("c")),
            ]),
          )
        ),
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
        FIError.Exp.(
          ap(
            Forward,
            var(Language.Var.of_literal("project_labels")),
            tuple([
              tuple_entries([
                labeled(Language.LabelName.of_literal("a"), int(1)),
                labeled(Language.LabelName.of_literal("b"), bool(true)),
                labeled(Language.LabelName.of_literal("c"), int(3)),
              ]),
              label_lit(
                ~ann=
                  Some(
                    Marks([
                      UnexpectedLabelSort(
                        Language.LabelName.of_literal("d"),
                      ),
                      InvalidLabel(
                        Language.LabelName.of_literal("d"),
                        [
                          Language.LabelName.of_literal("a"),
                          Language.LabelName.of_literal("b"),
                          Language.LabelName.of_literal("c"),
                        ],
                      ),
                    ]),
                  ),
                Language.LabelName.of_literal("d"),
              ),
            ]),
          )
        ),
      )
    ),
    test_case("project_labels with a single tuple and no labels", `Quick, () =>
      annotated_tree_test(
        {|project_labels(1, 2, 3)|},
        prod([unknown(Internal), unknown(Internal)]),
        FIError.Exp.(
          ap(
            Forward,
            var(Language.Var.of_literal("project_labels")),
            tuple([
              int(
                ~ann=Some(Marks([BuiltinError(ArgumentMustBeTuple)])),
                1,
              ),
              int(
                ~ann=
                  Some(
                    Marks([
                      BadLabel(
                        Exp(
                          Language.Readback.exp(Exp.int(2))
                          |> Option.value_exn,
                        ),
                      ),
                    ]),
                  ),
                2,
              ),
              int(
                ~ann=
                  Some(
                    Marks([
                      BadLabel(
                        Exp(
                          Language.Readback.exp(Exp.int(3))
                          |> Option.value_exn,
                        ),
                      ),
                    ]),
                  ),
                3,
              ),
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
            var(Language.Var.of_literal("project_labels")),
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
            var(Language.Var.of_literal("project_labels")),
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
            var(Language.Var.of_literal("project_labels")),
            tuple([]),
          )
        ),
      )
    ),
    test_case("project_labels with first arg unknown type", `Quick, () =>
      annotated_tree_test(
        {|project_labels(?, `a`)|},
        prod([unknown(Internal)]),
        FIError.Exp.(
          ap(
            Forward,
            var(Language.Var.of_literal("project_labels")),
            tuple([
              empty_hole(),
              label_lit(Language.LabelName.of_literal("a")),
            ]),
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
            var(Language.Var.of_literal("project_labels")),
            tuple([
              tuple_entries([
                labeled'(FIError.Label.empty_hole(), int(1)),
                labeled(Language.LabelName.of_literal("b"), bool(true)),
                labeled(Language.LabelName.of_literal("c"), int(3)),
              ]),
              label_lit(Language.LabelName.of_literal("b")),
              label_lit(Language.LabelName.of_literal("c")),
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
            var(Language.Var.of_literal("project_labels")),
            tuple_entries([
              labeled(Language.LabelName.of_literal("b"), int(3)),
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
            var(Language.Var.of_literal("project_labels")),
            [
              deferral(),
              label_lit(Language.LabelName.of_literal("a")),
              label_lit(Language.LabelName.of_literal("b")),
            ],
          )
        ),
      )
    }),
    test_case("project_labels with deferral in subsequent args", `Quick, () => {
      annotated_tree_test(
        {|project_labels((a=1, b=true, c=3), `a`, _, `c`)|},
        prod([int(), unknown(Internal), int()]),
        FIError.Exp.(
          ap(
            Forward,
            var(Language.Var.of_literal("project_labels")),
            tuple([
              tuple_entries([
                labeled(Language.LabelName.of_literal("a"), int(1)),
                labeled(Language.LabelName.of_literal("b"), bool(true)),
                labeled(Language.LabelName.of_literal("c"), int(3)),
              ]),
              label_lit(Language.LabelName.of_literal("a")),
              /* an Ap, not a DeferredAp, so its `_` is a stray one */
              deferral(
                ~ann=
                  Some(
                    Marks([
                      IsDeferral,
                      BadLabel(
                        Exp(
                          Language.Readback.exp(Exp.deferral())
                          |> Option.value_exn,
                        ),
                      ),
                    ]),
                  ),
                (),
              ),
              label_lit(Language.LabelName.of_literal("c")),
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
            var(Language.Var.of_literal("project_labels")),
            [deferral()],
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
        prod_entries([
          labeled(Language.LabelName.of_literal("a"), int()),
          labeled(Language.LabelName.of_literal("b"), bool()),
        ]),
        FIError.Exp.(
          ap(
            Forward,
            var(Language.Var.of_literal("select_labels")),
            tuple([
              tuple_entries([
                labeled(Language.LabelName.of_literal("a"), int(1)),
                labeled(Language.LabelName.of_literal("b"), bool(true)),
                labeled(Language.LabelName.of_literal("c"), int(3)),
              ]),
              label_lit(Language.LabelName.of_literal("a")),
              label_lit(Language.LabelName.of_literal("b")),
            ]),
          )
        ),
      )
    ),
    test_case("select_labels with more appropriate labels", `Quick, () =>
      annotated_tree_test(
        {|select_labels((a=1,b=2,c=3), `c`, `a`, `c`)|},
        prod_entries([
          labeled(Language.LabelName.of_literal("c"), int()),
          labeled(Language.LabelName.of_literal("a"), int()),
          labeled(Language.LabelName.of_literal("c"), int()),
        ]),
        FIError.Exp.(
          ap(
            Forward,
            var(Language.Var.of_literal("select_labels")),
            tuple([
              tuple_entries([
                labeled(Language.LabelName.of_literal("a"), int(1)),
                labeled(Language.LabelName.of_literal("b"), int(2)),
                labeled(Language.LabelName.of_literal("c"), int(3)),
              ]),
              label_lit(Language.LabelName.of_literal("c")),
              label_lit(Language.LabelName.of_literal("a")),
              label_lit(Language.LabelName.of_literal("c")),
            ]),
          )
        ),
      )
    ),
    test_case("select_labels with non-label", `Quick, () =>
      annotated_tree_test(
        {|select_labels((a=1, b=true, c=3), `a`, 3, `c`)|},
        prod_entries([
          labeled(Language.LabelName.of_literal("a"), int()),
          Unlabeled(unknown(Internal)),
          labeled(Language.LabelName.of_literal("c"), int()),
        ]),
        FIError.Exp.(
          ap(
            Forward,
            var(Language.Var.of_literal("select_labels")),
            tuple([
              tuple_entries([
                labeled(Language.LabelName.of_literal("a"), int(1)),
                labeled(Language.LabelName.of_literal("b"), bool(true)),
                labeled(Language.LabelName.of_literal("c"), int(3)),
              ]),
              label_lit(Language.LabelName.of_literal("a")),
              int(
                ~ann=
                  Some(
                    Marks([
                      BadLabel(
                        Exp(
                          Language.Readback.exp(Exp.int(3))
                          |> Option.value_exn,
                        ),
                      ),
                    ]),
                  ),
                3,
              ),
              label_lit(Language.LabelName.of_literal("c")),
            ]),
          )
        ),
      )
    ),
    test_case("select_labels with holes for labels", `Quick, () =>
      annotated_tree_test(
        {|select_labels((a=1, b="", c=true), `a`, ?, `c`)|},
        prod_entries([
          labeled(Language.LabelName.of_literal("a"), int()),
          Unlabeled(unknown(Internal)),
          labeled(Language.LabelName.of_literal("c"), bool()),
        ]),
        FIError.Exp.(
          ap(
            Forward,
            var(Language.Var.of_literal("select_labels")),
            tuple([
              tuple_entries([
                labeled(Language.LabelName.of_literal("a"), int(1)),
                labeled(Language.LabelName.of_literal("b"), string("")),
                labeled(Language.LabelName.of_literal("c"), bool(true)),
              ]),
              label_lit(Language.LabelName.of_literal("a")),
              empty_hole(),
              label_lit(Language.LabelName.of_literal("c")),
            ]),
          )
        ),
      )
    ),
    test_case("select_labels with label not in tuple", `Quick, () =>
      annotated_tree_test(
        {|select_labels((a=1, b=true, c=3), `d`)|},
        prod([unknown(Internal)]),
        FIError.Exp.(
          ap(
            Forward,
            var(Language.Var.of_literal("select_labels")),
            tuple([
              tuple_entries([
                labeled(Language.LabelName.of_literal("a"), int(1)),
                labeled(Language.LabelName.of_literal("b"), bool(true)),
                labeled(Language.LabelName.of_literal("c"), int(3)),
              ]),
              label_lit(
                ~ann=
                  Some(
                    Marks([
                      UnexpectedLabelSort(
                        Language.LabelName.of_literal("d"),
                      ),
                      InvalidLabel(
                        Language.LabelName.of_literal("d"),
                        [
                          Language.LabelName.of_literal("a"),
                          Language.LabelName.of_literal("b"),
                          Language.LabelName.of_literal("c"),
                        ],
                      ),
                    ]),
                  ),
                Language.LabelName.of_literal("d"),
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
            var(Language.Var.of_literal("select_labels")),
            tuple([
              int(
                ~ann=Some(Marks([BuiltinError(ArgumentMustBeTuple)])),
                1,
              ),
              int(
                ~ann=
                  Some(
                    Marks([
                      BadLabel(
                        Exp(
                          Language.Readback.exp(Exp.int(2))
                          |> Option.value_exn,
                        ),
                      ),
                    ]),
                  ),
                2,
              ),
              int(
                ~ann=
                  Some(
                    Marks([
                      BadLabel(
                        Exp(
                          Language.Readback.exp(Exp.int(3))
                          |> Option.value_exn,
                        ),
                      ),
                    ]),
                  ),
                3,
              ),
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
            var(Language.Var.of_literal("select_labels")),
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
            var(Language.Var.of_literal("select_labels")),
            tuple([]),
          )
        ),
      )
    ),
    test_case("select_labels with first arg unknown type", `Quick, () =>
      annotated_tree_test(
        {|select_labels(?, `a`)|},
        prod([unknown(Internal)]),
        FIError.Exp.(
          ap(
            Forward,
            var(Language.Var.of_literal("select_labels")),
            tuple([
              empty_hole(),
              label_lit(Language.LabelName.of_literal("a")),
            ]),
          )
        ),
      )
    ),
    test_case("select_labels with hole in tuple label position", `Quick, () =>
      annotated_tree_test(
        {|select_labels((?=1, b=true, c=3), `b`, `c`)|},
        prod_entries([
          labeled(Language.LabelName.of_literal("b"), bool()),
          labeled(Language.LabelName.of_literal("c"), int()),
        ]),
        FIError.Exp.(
          ap(
            Forward,
            var(Language.Var.of_literal("select_labels")),
            tuple([
              tuple_entries([
                labeled'(FIError.Label.empty_hole(), int(1)),
                labeled(Language.LabelName.of_literal("b"), bool(true)),
                labeled(Language.LabelName.of_literal("c"), int(3)),
              ]),
              label_lit(Language.LabelName.of_literal("b")),
              label_lit(Language.LabelName.of_literal("c")),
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
            var(Language.Var.of_literal("select_labels")),
            [
              deferral(),
              label_lit(Language.LabelName.of_literal("a")),
              label_lit(Language.LabelName.of_literal("b")),
            ],
          )
        ),
      )
    }),
    test_case("select_labels with deferral in subsequent args", `Quick, () => {
      annotated_tree_test(
        {|select_labels((a=1, b=true, c=3), `a`, _, `c`)|},
        prod_entries([
          labeled(Language.LabelName.of_literal("a"), int()),
          Unlabeled(unknown(Internal)),
          labeled(Language.LabelName.of_literal("c"), int()),
        ]),
        FIError.Exp.(
          ap(
            Forward,
            var(Language.Var.of_literal("select_labels")),
            tuple([
              tuple_entries([
                labeled(Language.LabelName.of_literal("a"), int(1)),
                labeled(Language.LabelName.of_literal("b"), bool(true)),
                labeled(Language.LabelName.of_literal("c"), int(3)),
              ]),
              label_lit(Language.LabelName.of_literal("a")),
              deferral(
                ~ann=
                  Some(
                    Marks([
                      IsDeferral,
                      BadLabel(
                        Exp(
                          Language.Readback.exp(Exp.deferral())
                          |> Option.value_exn,
                        ),
                      ),
                    ]),
                  ),
                (),
              ),
              label_lit(Language.LabelName.of_literal("c")),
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
            var(Language.Var.of_literal("select_labels")),
            [deferral()],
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
            var(Language.Var.of_literal("group_by_label")),
            tuple([
              list_lit([
                tuple_entries([
                  labeled(
                    Language.LabelName.of_literal("a"),
                    string("hello"),
                  ),
                  labeled(Language.LabelName.of_literal("b"), int(3)),
                ]),
              ]),
              label_lit(
                ~ann=
                  Some(
                    Marks([
                      InvalidLabel(
                        Language.LabelName.of_literal("c"),
                        [
                          Language.LabelName.of_literal("a"),
                          Language.LabelName.of_literal("b"),
                        ],
                      ),
                    ]),
                  ),
                Language.LabelName.of_literal("c"),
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
            var(Language.Var.of_literal("group_by_label")),
            tuple([
              list_lit([
                tuple_entries([
                  labeled(Language.LabelName.of_literal("a"), int(1)),
                  labeled(Language.LabelName.of_literal("b"), int(3)),
                ]),
              ]),
              label_lit(
                ~ann=
                  Some(
                    Marks([
                      BuiltinError(
                        PivotLabelIsNotString(computed(Typ.int())),
                      ),
                    ]),
                  ),
                Language.LabelName.of_literal("a"),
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
            var(Language.Var.of_literal("group_by_label")),
            tuple([
              list_lit([
                tuple_entries([
                  labeled(
                    Language.LabelName.of_literal("a"),
                    string("hello"),
                  ),
                  labeled(Language.LabelName.of_literal("b"), int(3)),
                ]),
              ]),
              int(
                ~ann=
                  Some(
                    Marks([
                      BadLabel(
                        Exp(
                          Language.Readback.exp(Exp.int(5))
                          |> Option.value_exn,
                        ),
                      ),
                    ]),
                  ),
                5,
              ),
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
            var(Language.Var.of_literal("group_by_label")),
            tuple([
              int(
                ~ann=
                  Some(Marks([BuiltinError(ArgumentMustBeListOfTuples)])),
                5,
              ),
              label_lit(Language.LabelName.of_literal("a")),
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
            var(Language.Var.of_literal("group_by_label")),
            tuple([
              list_lit([
                tuple_entries([
                  labeled(
                    Language.LabelName.of_literal("a"),
                    string("hello"),
                  ),
                  labeled(Language.LabelName.of_literal("b"), int(3)),
                ]),
              ]),
              label_lit(
                ~ann=
                  Some(
                    Marks([
                      UnexpectedLabelSort(
                        Language.LabelName.of_literal("a"),
                      ),
                    ]),
                  ),
                Language.LabelName.of_literal("a"),
              ),
              label_lit(
                ~ann=
                  Some(
                    Marks([
                      UnexpectedLabelSort(
                        Language.LabelName.of_literal("b"),
                      ),
                    ]),
                  ),
                Language.LabelName.of_literal("b"),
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
            var(Language.Var.of_literal("group_by_label")),
            tuple([
              list_lit([
                tuple_entries([
                  labeled(
                    Language.LabelName.of_literal("a"),
                    string("hello"),
                  ),
                  labeled'(FIError.Label.empty_hole(), int(3)),
                  labeled(Language.LabelName.of_literal("c"), int(4)),
                ]),
              ]),
              label_lit(Language.LabelName.of_literal("a")),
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
            var(Language.Var.of_literal("group_by_label")),
            tuple([
              empty_hole(),
              label_lit(Language.LabelName.of_literal("a")),
            ]),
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
              var(Language.Var.of_literal("group_by_label")),
              tuple([
                list_lit([
                  asc(
                    tuple_entries([
                      labeled(
                        Language.LabelName.of_literal("a"),
                        string("hello"),
                      ),
                      labeled(Language.LabelName.of_literal("b"), int(3)),
                    ]),
                    Typ.empty_hole(),
                  ),
                ]),
                label_lit(Language.LabelName.of_literal("b")),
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
              var(Language.Var.of_literal("group_by_label")),
              tuple([
                list_lit([
                  tuple_entries([
                    labeled(
                      Language.LabelName.of_literal("a"),
                      string("hello"),
                    ),
                    labeled(Language.LabelName.of_literal("b"), int(3)),
                  ]),
                ]),
                asc(
                  ~ann=
                    Some(
                      Marks([
                        BadLabel(
                          Exp(
                            FTemp.(
                              Exp.(
                                Language.Readback.exp(
                                  asc(
                                    label_lit(
                                      Language.LabelName.of_literal("a"),
                                    ),
                                    Typ.empty_hole(),
                                  ),
                                )
                                |> Option.value_exn
                              )
                            ),
                          ),
                        ),
                      ]),
                    ),
                  label_lit(
                    ~ann=
                      Some(
                        Marks([
                          UnexpectedLabelSort(
                            Language.LabelName.of_literal("a"),
                          ),
                        ]),
                      ),
                    Language.LabelName.of_literal("a"),
                  ),
                  Typ.empty_hole(),
                ),
              ]),
            )
          )
        ),
      )
    ),
    test_case("group_by_label with single deferral - arity error", `Quick, () => {
      annotated_tree_test(
        {|group_by_label(_)|},
        unknown(Internal),
        FIError.Exp.(
          deferred_ap(
            ~ann=Some(Marks([BuiltinError(Exactly2Arguments)])),
            var(Language.Var.of_literal("group_by_label")),
            [deferral()],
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
            var(Language.Var.of_literal("group_by_label")),
            [deferral(), deferral(), deferral()],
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
        prod_entries([labeled(Language.LabelName.of_literal("c"), int())]),
        FIError.Exp.(
          ap(
            Forward,
            var(Language.Var.of_literal("omit_labels")),
            tuple([
              tuple_entries([
                labeled(Language.LabelName.of_literal("a"), int(1)),
                labeled(Language.LabelName.of_literal("b"), bool(true)),
                labeled(Language.LabelName.of_literal("c"), int(3)),
              ]),
              label_lit(Language.LabelName.of_literal("a")),
              label_lit(Language.LabelName.of_literal("b")),
            ]),
          )
        ),
      )
    ),
    test_case("omit_labels with non-label", `Quick, () =>
      annotated_tree_test(
        {|omit_labels((a=1, b=true, c=3), `a`, 3, `c`)|},
        prod_entries([labeled(Language.LabelName.of_literal("b"), bool())]),
        FIError.Exp.(
          ap(
            Forward,
            var(Language.Var.of_literal("omit_labels")),
            tuple([
              tuple_entries([
                labeled(Language.LabelName.of_literal("a"), int(1)),
                labeled(Language.LabelName.of_literal("b"), bool(true)),
                labeled(Language.LabelName.of_literal("c"), int(3)),
              ]),
              label_lit(Language.LabelName.of_literal("a")),
              int(
                ~ann=
                  Some(
                    Marks([
                      BadLabel(
                        Exp(
                          Language.Readback.exp(Exp.int(3))
                          |> Option.value_exn,
                        ),
                      ),
                    ]),
                  ),
                3,
              ),
              label_lit(Language.LabelName.of_literal("c")),
            ]),
          )
        ),
      )
    ),
    test_case("omit_labels with holes for labels to omit", `Quick, () =>
      annotated_tree_test(
        {|omit_labels((a=1, b="", c=true), `a`, ?, `c`)|},
        prod_entries([
          labeled(Language.LabelName.of_literal("b"), string()),
        ]),
        FIError.Exp.(
          ap(
            Forward,
            var(Language.Var.of_literal("omit_labels")),
            tuple([
              tuple_entries([
                labeled(Language.LabelName.of_literal("a"), int(1)),
                labeled(Language.LabelName.of_literal("b"), string("")),
                labeled(Language.LabelName.of_literal("c"), bool(true)),
              ]),
              label_lit(Language.LabelName.of_literal("a")),
              empty_hole(),
              label_lit(Language.LabelName.of_literal("c")),
            ]),
          )
        ),
      )
    ),
    test_case("omit_labels with label not in tuple", `Quick, () =>
      annotated_tree_test(
        {|omit_labels((a=1, b=true, c=3), `d`)|},
        prod_entries([
          labeled(Language.LabelName.of_literal("a"), int()),
          labeled(Language.LabelName.of_literal("b"), bool()),
          labeled(Language.LabelName.of_literal("c"), int()),
        ]),
        FIError.Exp.(
          ap(
            Forward,
            var(Language.Var.of_literal("omit_labels")),
            tuple([
              tuple_entries([
                labeled(Language.LabelName.of_literal("a"), int(1)),
                labeled(Language.LabelName.of_literal("b"), bool(true)),
                labeled(Language.LabelName.of_literal("c"), int(3)),
              ]),
              label_lit(
                ~ann=
                  Some(
                    Marks([
                      UnexpectedLabelSort(
                        Language.LabelName.of_literal("d"),
                      ),
                      InvalidLabel(
                        Language.LabelName.of_literal("d"),
                        [
                          Language.LabelName.of_literal("a"),
                          Language.LabelName.of_literal("b"),
                          Language.LabelName.of_literal("c"),
                        ],
                      ),
                    ]),
                  ),
                Language.LabelName.of_literal("d"),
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
            var(Language.Var.of_literal("omit_labels")),
            tuple([
              tuple_entries([
                labeled'(FIError.Label.empty_hole(), int(1)),
                labeled(Language.LabelName.of_literal("b"), bool(true)),
                labeled(Language.LabelName.of_literal("c"), int(3)),
              ]),
              label_lit(Language.LabelName.of_literal("b")),
              label_lit(Language.LabelName.of_literal("c")),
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
            var(Language.Var.of_literal("omit_labels")),
            tuple([
              int(
                ~ann=Some(Marks([BuiltinError(ArgumentMustBeTuple)])),
                1,
              ),
              int(
                ~ann=
                  Some(
                    Marks([
                      BadLabel(
                        Exp(
                          Language.Readback.exp(Exp.int(2))
                          |> Option.value_exn,
                        ),
                      ),
                    ]),
                  ),
                2,
              ),
              int(
                ~ann=
                  Some(
                    Marks([
                      BadLabel(
                        Exp(
                          Language.Readback.exp(Exp.int(3))
                          |> Option.value_exn,
                        ),
                      ),
                    ]),
                  ),
                3,
              ),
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
            var(Language.Var.of_literal("omit_labels")),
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
            var(Language.Var.of_literal("omit_labels")),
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
            var(Language.Var.of_literal("omit_labels")),
            tuple([
              empty_hole(),
              label_lit(Language.LabelName.of_literal("a")),
            ]),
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
            var(Language.Var.of_literal("omit_labels")),
            tuple([
              tuple_entries([
                Unlabeled(int(1)),
                Unlabeled(int(2)),
                labeled(Language.LabelName.of_literal("a"), int(3)),
              ]),
              label_lit(Language.LabelName.of_literal("a")),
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
            var(Language.Var.of_literal("omit_labels")),
            [
              deferral(),
              label_lit(Language.LabelName.of_literal("a")),
              label_lit(Language.LabelName.of_literal("b")),
            ],
          )
        ),
      )
    }),
    test_case("omit_labels with deferral in subsequent args", `Quick, () => {
      annotated_tree_test(
        {|omit_labels((a=1, b=true, c=3), `a`, _, `c`)|},
        prod_entries([labeled(Language.LabelName.of_literal("b"), bool())]),
        FIError.Exp.(
          ap(
            Forward,
            var(Language.Var.of_literal("omit_labels")),
            tuple([
              tuple_entries([
                labeled(Language.LabelName.of_literal("a"), int(1)),
                labeled(Language.LabelName.of_literal("b"), bool(true)),
                labeled(Language.LabelName.of_literal("c"), int(3)),
              ]),
              label_lit(Language.LabelName.of_literal("a")),
              deferral(
                ~ann=
                  Some(
                    Marks([
                      IsDeferral,
                      BadLabel(
                        Exp(
                          Language.Readback.exp(Exp.deferral())
                          |> Option.value_exn,
                        ),
                      ),
                    ]),
                  ),
                (),
              ),
              label_lit(Language.LabelName.of_literal("c")),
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
            var(Language.Var.of_literal("omit_labels")),
            [deferral()],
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
            var(Language.Var.of_literal("omit_labels")),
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
          ap(
            Forward,
            var(Language.Var.of_literal("omit_all_labels")),
            tuple([int(1), int(2)]),
          )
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
            var(Language.Var.of_literal("omit_all_labels")),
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
        FIError.Exp.(
          ap(
            Forward,
            var(Language.Var.of_literal("omit_all_labels")),
            empty_hole(),
          )
        ),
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
            var(Language.Var.of_literal("omit_all_labels")),
            tuple_entries([
              labeled'(FIError.Label.empty_hole(), int(1)),
              labeled(Language.LabelName.of_literal("b"), int(2)),
              labeled(Language.LabelName.of_literal("c"), int(3)),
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
