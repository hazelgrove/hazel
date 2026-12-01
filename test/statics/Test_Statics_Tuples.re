open Language;
open Alcotest;
open Test_Statics_Prelude;
open FTemp;
open Typ;
module TupleExtension = {
  let tests = [
    fully_consistent_typecheck(
      "Tuple extension",
      {|(a=0, 1, b=2) ... (a=1, 3, c=4)|},
      Some(
        prod_entries([
          labeled(LabelName.of_literal("a"), int()),
          Unlabeled(int()),
          labeled(LabelName.of_literal("b"), int()),
          Unlabeled(int()),
          labeled(LabelName.of_literal("c"), int()),
        ]),
      ),
    ),
    fully_consistent_typecheck(
      "Tuple extension with type alias",
      {|type Person = (name=String, age=Int) in
        type Date = (year=Int, month=Int, day=Int) in

        let p : Person = in
        let d : Date = in
        p ... d|},
      Some(
        prod_entries([
          labeled(LabelName.of_literal("name"), string()),
          labeled(LabelName.of_literal("age"), int()),
          labeled(LabelName.of_literal("year"), int()),
          labeled(LabelName.of_literal("month"), int()),
          labeled(LabelName.of_literal("day"), int()),
        ]),
      ),
    ),
    test_case("Tuple extension with non-tuple args", `Quick, () =>
      annotated_tree_test(
        "1 ... 2",
        unknown(Internal),
        FIError.(
          Exp.(
            tuple_extension(
              int(~ann=Some(Marks([TupleExtensionRequiresTuples])), 1),
              int(~ann=Some(Marks([TupleExtensionRequiresTuples])), 2),
            )
          )
        ),
      )
    ),
    test_case("Tuple extension with hole", `Quick, () =>
      annotated_tree_test(
        "? ... (3, 4)",
        unknown(Internal),
        FIError.Exp.(
          tuple_extension(empty_hole(), tuple([int(3), int(4)]))
        ),
      )
    ),
    test_case("Tuple extension with hole in label position", `Quick, () =>
      annotated_tree_test(
        "(?=1, 2) ... (3, 4)",
        prod_entries([
          labeled'(Label.empty_hole(), int()),
          Unlabeled(int()),
          Unlabeled(int()),
          Unlabeled(int()),
        ]),
        FIError.Exp.(
          tuple_extension(
            tuple_entries([labeled'(FIError.Label.empty_hole(), int(1))]),
            tuple([int(2), int(3), int(4)]),
          )
        ),
      )
    ),
  ];
};

module ProductProjection = {
  let tests = [
    fully_consistent_typecheck(
      "Consistent Type-level product projection",
      {|type T = (a=Int, String) in 1 : T.a |},
      Some(
        prod_projection(
          prod_entries([
            labeled(LabelName.of_literal("a"), int()),
            Unlabeled(string()),
          ]),
          Label.label(LabelName.of_literal("a")),
        ),
      ),
    ),
    test_case("Inconsistent Type-level product projection", `Quick, () => {
      annotated_tree_test(
        {|type T = (a=Int, String) in "" : T.a |},
        Typ.(
          prod_projection(
            prod_entries([
              labeled(LabelName.of_literal("a"), int()),
              Unlabeled(string()),
            ]),
            Label.label(LabelName.of_literal("a")),
          )
        ),
        FIError.(
          Exp.(
            ty_alias(
              TPat.var(TypVar.of_literal("T")),
              Typ.(
                prod_entries([
                  labeled(LabelName.of_literal("a"), int()),
                  Unlabeled(string()),
                ])
              ),
              asc(
                string(
                  ~ann=
                    FTemp.Typ.(
                      Some(
                        Marks([
                          ExpectationMismatch({
                            ana: computed(int()),
                            ana_written:
                              Some(
                                Language.Readback.typ(
                                  prod_projection(
                                    var(TypVar.of_literal("T")),
                                    FTemp.Label.label(
                                      LabelName.of_literal("a"),
                                    ),
                                  ),
                                )
                                |> Option.value_exn,
                              ),
                            syn: computed(string()),
                          }),
                        ]),
                      )
                    ),
                  "",
                ),
                Typ.(
                  prod_projection(
                    var(TypVar.of_literal("T")),
                    Label.label(LabelName.of_literal("a")),
                  )
                ),
              ),
            )
          )
        ),
      )
    }),
    test_case("Missing label projection", `Quick, () => {
      FIError.(
        annotated_tree_test(
          {|type T = (a=Int, String) in 1 : T.b |},
          prod_projection(
            prod_entries([
              labeled(LabelName.of_literal("a"), int()),
              Unlabeled(string()),
            ]),
            IdTagged.FreshGrammar.Label.label(LabelName.of_literal("b")),
          ),
          FIError.Exp.(
            ty_alias(
              TPat.var(TypVar.of_literal("T")),
              Typ.(
                prod_entries([
                  labeled(LabelName.of_literal("a"), int()),
                  Unlabeled(string()),
                ])
              ),
              asc(
                int(1),
                Typ.(
                  prod_projection(
                    var(TypVar.of_literal("T")),
                    Label.label(
                      ~ann=
                        Some(
                          Marks([
                            Mark.InvalidLabel(
                              LabelName.of_literal("b"),
                              [LabelName.of_literal("a")],
                            ),
                          ]),
                        ),
                      LabelName.of_literal("b"),
                    ),
                  )
                ),
              ),
            )
          ),
        )
      )
    }),
  ];
};

module ExplicitlyUnlabeledTuples = {
  let tests = [
    fully_consistent_typecheck(
      ~normalize=true,
      "Explicitly unlabeled tuple in let binding",
      {|(_=1) : (_=Int)|},
      Some(prod([int()])),
    ),
    fully_consistent_typecheck(
      ~normalize=true,
      "Multiple elements explicitly unlabeled",
      {|(_=1, _="") : (_=Int, _=String)|},
      Some(prod([int(), string()])),
    ),
    fully_consistent_typecheck(
      ~normalize=true,
      "Explicitly unlabeled elements with implicit type",
      {|(_=1,_="") : (Int, String)|},
      Some(prod([int(), string()])),
    ),
    fully_consistent_typecheck(
      ~normalize=true,
      "Implicitly unlabeled elements with explicitly unlabeled types",
      {|(1,"") : (_=Int, _=String)|},
      Some(prod([int(), string()])),
    ),
    test_case(
      "Marks are placed on elements",
      `Quick,
      () => {
        /* a singleton's `=` tile is its tuple's, so it shows the tuple's marks */
        let tuple_ann =
          Some(
            FTemp.Typ.(
              Marks([
                ExpectationMismatch({
                  ana:
                    computed(
                      parens(
                        prod_entries([
                          labeled'(Label.explicit_nonlabel(), string()),
                        ]),
                      ),
                    ),
                  ana_written:
                    Some(
                      Language.Readback.typ(
                        parens(
                          prod_entries([
                            labeled'(Label.explicit_nonlabel(), string()),
                          ]),
                        ),
                      )
                      |> Option.value_exn,
                    ),
                  syn: computed(prod([int()])),
                }),
              ])
            ),
          );
        annotated_tree_test(
          {|(_=1) : (_=String)|},
          prod_entries([labeled'(Label.explicit_nonlabel(), string())]),
          FIError.(
            Exp.(
              asc(
                tuple_entries(
                  ~ann=tuple_ann,
                  [
                    labeled'(
                      ~ann=tuple_ann,
                      FIError.Label.explicit_nonlabel(),
                      int(
                        ~ann=
                          Some(
                            FTemp.Typ.(
                              Marks([
                                ExpectationMismatch({
                                  ana: computed(string()),
                                  ana_written: None,
                                  syn: computed(int()),
                                }),
                              ])
                            ),
                          ),
                        1,
                      ),
                    ),
                  ],
                ),
                Typ.(
                  parens(
                    prod_entries([
                      labeled'(Label.explicit_nonlabel(), string()),
                    ]),
                  )
                ),
              )
            )
          ),
        );
      },
    ),
    fully_consistent_typecheck(
      ~normalize=true,
      "Explicitly unlabeled tuple extension",
      {|let typed_single : (_=Int) = (_=42) in typed_single|},
      Some(prod([int()])),
    ),
  ];
};
let tests = (
  "Statics.Tuples",
  [
    test_case(
      "Typechecking fails for unlabeled variable being assigned to labeled tuple",
      `Quick,
      () => {
      annotated_tree_test(
        "let x = (1, 2) in let y : (a=Int, b=Int) = x in y",
        Typ.prod_entries([
          labeled(LabelName.of_literal("a"), int()),
          labeled(LabelName.of_literal("b"), int()),
        ]),
        FIError.(
          Exp.(
            let_(
              Pat.(var(Var.of_literal("x"))),
              parens(tuple([int(1), int(2)])),
              let_(
                Pat.(
                  asc(
                    var(Var.of_literal("y")),
                    Typ.(
                      parens(
                        prod_entries([
                          labeled(LabelName.of_literal("a"), int()),
                          labeled(LabelName.of_literal("b"), int()),
                        ]),
                      )
                    ),
                  )
                ),
                var(
                  ~ann=
                    Some(
                      FTemp.Typ.(
                        Marks([
                          ExpectationMismatch({
                            ana:
                              computed(
                                parens(
                                  prod_entries([
                                    labeled(
                                      LabelName.of_literal("a"),
                                      int(),
                                    ),
                                    labeled(
                                      LabelName.of_literal("b"),
                                      int(),
                                    ),
                                  ]),
                                ),
                              ),
                            ana_written: None,
                            syn: computed(prod([int(), int()])),
                          }),
                        ])
                      ),
                    ),
                  Var.of_literal("x"),
                ),
                var(Var.of_literal("y")),
              ),
            )
          )
        ),
      )
    }),
    fully_consistent_typecheck(
      "Assigning labeled tuple to variable",
      "let x = (l=32) in let y : (l=Int) = x in y",
      Some(prod_entries([labeled(LabelName.of_literal("l"), int())])),
    ),
    fully_consistent_typecheck(
      "Singleton Labeled Tuple ascription in let",
      "let x : (l=String) = (\"a\") in x",
      Some(prod_entries([labeled(LabelName.of_literal("l"), string())])),
    ),
    test_case(
      "Singleton Labeled Tuple ascription in let with wrong type should fail",
      `Quick,
      () => {
      annotated_tree_test(
        "let x : (l=String) = 1 in x",
        prod_entries([labeled(LabelName.of_literal("l"), string())]),
        FIError.(
          Exp.(
            let_(
              Pat.(
                asc(
                  var(Var.of_literal("x")),
                  Typ.(
                    parens(
                      prod_entries([
                        labeled(LabelName.of_literal("l"), string()),
                      ]),
                    )
                  ),
                )
              ),
              int(
                ~ann=
                  Some(
                    FTemp.Typ.(
                      Marks([
                        ExpectationMismatch({
                          ana: computed(string()),
                          ana_written: None,
                          syn: computed(int()),
                        }),
                      ])
                    ),
                  ),
                1,
              ),
              var(Var.of_literal("x")),
            )
          )
        ),
      )
    }),
    fully_consistent_typecheck(
      "Singleton Labeled Tuple with specified label",
      "let x : (l=String) = (l=\"a\") in x",
      Some(prod_entries([labeled(LabelName.of_literal("l"), string())])),
    ),
    fully_consistent_typecheck(
      "Labeled tuple with multiple labels",
      {|(l=32, l2="")|},
      Some(
        prod_entries([
          labeled(LabelName.of_literal("l"), int()),
          labeled(LabelName.of_literal("l2"), string()),
        ]),
      ),
    ),
    fully_consistent_typecheck(
      "Let statement that adds labels during elaboration",
      {|let x : (name=String, age=Int)= ("Bob", 20) in x|},
      Some(
        prod_entries([
          labeled(LabelName.of_literal("name"), string()),
          labeled(LabelName.of_literal("age"), int()),
        ]),
      ),
    ),
    fully_consistent_typecheck(
      "Duplicate singleton labels",
      {|let y : (l=(l=Int)) = (l=1) in y|},
      Some(
        prod_entries([
          labeled(
            LabelName.of_literal("l"),
            parens(
              prod_entries([labeled(LabelName.of_literal("l"), int())]),
            ),
          ),
        ]),
      ),
    ),
    fully_consistent_typecheck(
      "Reconstructed labeled tuple without values",
      {|let x : (l=|},
      Some(unknown(Internal)),
    ),
    fully_consistent_typecheck(
      "Singleton labeled argument let with unknown type",
      {|let x : (a=?) = (a=1) in x|},
      Some(
        prod_entries([
          labeled(LabelName.of_literal("a"), unknown(Hole(EmptyHole))),
        ]),
      ),
    ),
    fully_consistent_typecheck(
      "nested different singleton labeled arguments",
      {|let x : (b=c=String) = b="" in x|},
      Some(
        prod_entries([
          labeled(
            LabelName.of_literal("b"),
            prod_entries([labeled(LabelName.of_literal("c"), string())]),
          ),
        ]),
      ),
    ),
    fully_consistent_typecheck(
      "nested different singleton labeled arguments",
      {|let x : (a=b=c=?) = b=? in x|},
      Some(
        prod_entries([
          labeled(
            LabelName.of_literal("a"),
            prod_entries([
              labeled(
                LabelName.of_literal("b"),
                prod_entries([
                  labeled(
                    LabelName.of_literal("c"),
                    unknown(Hole(EmptyHole)),
                  ),
                ]),
              ),
            ]),
          ),
        ]),
      ),
    ),
    fully_consistent_typecheck(
      "Singleton labeled argument function application with unknown type",
      {|(fun a=x->x)(a=1)|},
      Some(unknown(Internal)),
    ),
    fully_consistent_typecheck(
      "Singleton labeled argument function application with no labeled param",
      {|(fun a=x->x)(1)|},
      Some(unknown(Internal)),
    ),
    fully_consistent_typecheck(
      "Singleton labeled argument not labeled in pattern",
      {|let x : (a=Int) -> Int = fun a -> a in x(2)|},
      Some(int()),
    ),
    test_case("Unknown label in last position", `Quick, () => {
      annotated_tree_test(
        {|(1, 1.2, z="hello") : (a=Int, b=Float, String)|},
        prod_entries([
          labeled(LabelName.of_literal("a"), int()),
          labeled(LabelName.of_literal("b"), float()),
          Unlabeled(string()),
        ]),
        FIError.(
          Exp.(
            asc(
              parens(
                tuple_entries([
                  Unlabeled(int(1)),
                  Unlabeled(float(1.2)),
                  labeled(
                    ~label_ann=
                      Some(
                        Marks([
                          InvalidLabel(
                            LabelName.of_literal("z"),
                            [
                              LabelName.of_literal("a"),
                              LabelName.of_literal("b"),
                            ],
                          ),
                        ]),
                      ),
                    LabelName.of_literal("z"),
                    string("hello"),
                  ),
                ]),
              ),
              Typ.(
                parens(
                  prod_entries([
                    labeled(LabelName.of_literal("a"), int()),
                    labeled(LabelName.of_literal("b"), float()),
                    Unlabeled(string()),
                  ]),
                )
              ),
            )
          )
        ),
      )
    }),
    test_case(
      "Duplicate label synthesis",
      `Quick,
      () => {
        let label_error: option(issue) =
          Some(
            Marks([
              DuplicateLabel(
                LabelName.of_literal("a"),
                computed(FTemp.Typ.label(LabelName.of_literal("a"))),
              ),
            ]),
          );
        annotated_tree_test(
          {|(a="hello", a=3)|},
          prod_entries([
            labeled(LabelName.of_literal("a"), unknown(Internal)),
          ]),
          FIError.(
            Exp.(
              parens(
                tuple_entries([
                  labeled(
                    ~label_ann=label_error,
                    LabelName.of_literal("a"),
                    string("hello"),
                  ),
                  labeled(
                    ~label_ann=label_error,
                    LabelName.of_literal("a"),
                    int(3),
                  ),
                ]),
              )
            )
          ),
        );
      },
    ),
    inconsistent_typecheck(
      "Repeated label ascribed to a labeled tuple type",
      parse_exp({|((a=1, a=2) : (a=Int, b=Int))|}),
    ),
    test_case("Bad label projection", `Quick, () => {
      annotated_tree_test(
        {|(1, 2) . 1|},
        unknown(Internal),
        FIError.(
          Exp.(
            dot(
              tuple([int(1), int(2)]),
              FIError.Label.invalid(
                ~ann=Some(Marks([BadToken("1")])),
                "1",
              ),
            )
          )
        ),
      )
    }),
    test_case("Singleton Bad label synthesis", `Quick, () => {
      annotated_tree_test(
        {|(1="hello")|},
        prod_entries([
          labeled'(IdTagged.FreshGrammar.Label.empty_hole(), string()),
        ]),
        FIError.(
          Exp.(
            parens(
              tuple_entries([
                labeled'(
                  FIError.Label.invalid(
                    ~ann=Some(Marks([BadToken("1")])),
                    "1",
                  ),
                  string("hello"),
                ),
              ]),
            )
          )
        ),
      )
    }),
    test_case("Bad label synthesis", `Quick, () => {
      annotated_tree_test(
        {|(1="hello", a=3)|},
        prod_entries([
          labeled'(IdTagged.FreshGrammar.Label.empty_hole(), string()),
          labeled(LabelName.of_literal("a"), int()),
        ]),
        FIError.(
          Exp.(
            parens(
              tuple_entries([
                labeled'(
                  FIError.Label.invalid(
                    ~ann=Some(Marks([BadToken("1")])),
                    "1",
                  ),
                  string("hello"),
                ),
                labeled(LabelName.of_literal("a"), int(3)),
              ]),
            )
          )
        ),
      )
    }),
    test_case("Extra Label", `Quick, () => {
      annotated_tree_test(
        {|let extra_label : (Int, a=String) = (c=1, a="hello") in true|},
        bool(),
        FIError.(
          Exp.(
            let_(
              Pat.(
                asc(
                  var(
                    ~ann=
                      Some(
                        Warnings([
                          Pat(
                            UnusedVar(
                              Language.Var.of_literal("extra_label"),
                            ),
                          ),
                        ]),
                      ),
                    Var.of_literal("extra_label"),
                  ),
                  Typ.(
                    parens(
                      prod_entries([
                        Unlabeled(int()),
                        labeled(LabelName.of_literal("a"), string()),
                      ]),
                    )
                  ),
                )
              ),
              parens(
                tuple_entries([
                  labeled(
                    ~label_ann=
                      Some(
                        Marks([
                          InvalidLabel(
                            LabelName.of_literal("c"),
                            [LabelName.of_literal("a")],
                          ),
                        ]),
                      ),
                    LabelName.of_literal("c"),
                    int(1),
                  ),
                  labeled(LabelName.of_literal("a"), string("hello")),
                ]),
              ),
              bool(true),
            )
          )
        ),
      )
    }),
    test_case(
      "tuple ascribed to non-tuple",
      `Quick,
      () => {
        /* the tuple owns its entries' `=` tiles, so they show its marks */
        let tuple_ann =
          Some(
            Marks([
              ExpectationMismatch({
                ana: computed(FTemp.Typ.int()),
                ana_written:
                  Some(
                    Language.Readback.typ(FTemp.Typ.int()) |> Option.value_exn,
                  ),
                syn:
                  computed(
                    FTemp.Typ.(
                      prod_entries([
                        labeled(LabelName.of_literal("a"), int()),
                        labeled(LabelName.of_literal("b"), int()),
                      ])
                    ),
                  ),
              }),
            ]),
          );
        annotated_tree_test(
          {|(a=1, b=2) : Int|},
          FTemp.Typ.int(),
          FIError.(
            Exp.(
              asc(
                parens(
                  ~ann=tuple_ann,
                  tuple_entries(
                    ~ann=tuple_ann,
                    [
                      labeled(
                        ~ann=tuple_ann,
                        LabelName.of_literal("a"),
                        int(1),
                      ),
                      labeled(
                        ~ann=tuple_ann,
                        LabelName.of_literal("b"),
                        int(2),
                      ),
                    ],
                  ),
                ),
                Typ.int(),
              )
            )
          ),
        );
      },
    ),
    fully_consistent_typecheck(
      "Projection from list of labeled tuples",
      {|[(a=1, b=false), (a=2, b=true)].a|},
      Some(list(int())),
    ),
    fully_consistent_typecheck(
      "Projection of labeled tuple with annotation",
      {|((a=1) : (a=Int)).a|},
      Some(int()),
    ),
    fully_consistent_typecheck(
      "Projection of labeled tuple list with annotation",
      {|([(a=1)] : [(a=Int)]).a|},
      Some(list(int())),
    ),
    test_case(
      "Term left of = is marked as a bad label",
      `Quick,
      () => {
        let info_map = statics(parse_exp("(1 + 1 = 2)"));
        let binop_marks =
          Id.Map.fold(
            (_id, info: Info.t, acc) =>
              switch (info) {
              | InfoExp({user_term: {term: BinOp(_), _}, marks, _}) =>
                marks @ acc
              | _ => acc
              },
            info_map,
            [],
          );
        check(
          Alcotest.bool,
          "the sum carries BadLabel",
          true,
          List.exists(
            ~f=
              (m: Mark.t) =>
                switch (m) {
                | BadLabel(_) => true
                | _ => false
                },
            binop_marks,
          ),
        );
      },
    ),
    test_case("Label not in tuple", `Quick, () => {
      annotated_tree_test(
        {|'a'|},
        unknown(Internal),
        FIError.(
          Exp.(
            label_lit(
              ~ann=
                Some(
                  Marks([UnexpectedLabelSort(LabelName.of_literal("a"))]),
                ),
              LabelName.of_literal("a"),
            )
          )
        ),
      )
    }),
    test_case("Label pattern not in tuple", `Quick, () => {
      annotated_tree_test(
        {|let 'a' = 1 in 2|},
        int(),
        FIError.(
          Exp.(
            let_(
              Pat.label(
                ~ann=
                  Some(
                    Marks([UnexpectedLabelSort(LabelName.of_literal("a"))]),
                  ),
                LabelName.of_literal("a"),
              ),
              int(1),
              int(2),
            )
          )
        ),
      )
    }),
    fully_consistent_typecheck(
      "Projection of unknown",
      {|((a=1) : ?) .a|},
      Some(unknown(Internal)),
    ),
    fully_consistent_typecheck(
      "Projection of list of unknown",
      {|([(a=1) : ?]).a|},
      Some(list(unknown(Internal))),
    ),
    test_case(
      "Nested tuple with duplicate labels",
      `Quick,
      () => {
        let duplicate_a_label_exp_ann: option(issue) =
          Some(
            Marks([
              DuplicateLabel(
                LabelName.of_literal("a"),
                computed(FTemp.Typ.label(LabelName.of_literal("a"))),
              ),
            ]),
          );
        annotated_tree_test(
          {|((a=1,a=2), 3)|},
          prod([
            prod_entries([
              labeled(LabelName.of_literal("a"), unknown(Internal)),
            ]),
            int(),
          ]),
          FIError.(
            Exp.(
              tuple([
                parens(
                  tuple_entries([
                    labeled(
                      ~label_ann=duplicate_a_label_exp_ann,
                      LabelName.of_literal("a"),
                      int(1),
                    ),
                    labeled(
                      ~label_ann=duplicate_a_label_exp_ann,
                      LabelName.of_literal("a"),
                      int(2),
                    ),
                  ]),
                ),
                int(3),
              ])
            )
          ),
        );
      },
    ),
    test_case(
      "Duplicate labels in patterns collapse duplicates",
      `Quick,
      () => {
        let duplicate_a_label_pat_ann: option(issue) =
          Some(
            Marks([
              DuplicateLabel(
                LabelName.of_literal("a"),
                computed(FTemp.Typ.label(LabelName.of_literal("a"))),
              ),
            ]),
          );
        annotated_tree_test(
          {|fun (a=a, a=b) -> 1|},
          arrow(
            prod_entries([
              labeled(LabelName.of_literal("a"), unknown(Internal)),
            ]),
            int(),
          ),
          FIError.(
            Exp.(
              fun_(
                Pat.(
                  parens(
                    tuple_entries([
                      labeled(
                        ~label_ann=duplicate_a_label_pat_ann,
                        LabelName.of_literal("a"),
                        var(
                          ~ann=
                            Some(
                              Warnings([
                                Pat(
                                  UnusedVar(Language.Var.of_literal("a")),
                                ),
                              ]),
                            ),
                          Var.of_literal("a"),
                        ),
                      ),
                      labeled(
                        ~label_ann=duplicate_a_label_pat_ann,
                        LabelName.of_literal("a"),
                        var(
                          ~ann=
                            Some(
                              Warnings([
                                Pat(
                                  UnusedVar(Language.Var.of_literal("b")),
                                ),
                              ]),
                            ),
                          Var.of_literal("b"),
                        ),
                      ),
                    ]),
                  )
                ),
                int(1),
                None,
                None,
              )
            )
          ),
        );
      },
    ),
    test_case(
      "Duplicate labels in type",
      `Quick,
      () => {
        let duplicate_a: option(issue) =
          Some(
            Marks([
              DuplicateLabel(
                LabelName.of_literal("a"),
                computed(FTemp.Typ.label(LabelName.of_literal("a"))),
              ),
            ]),
          );
        annotated_tree_test(
          "(a=?) : (a=Int, a=String)",
          Typ.prod_entries([
            labeled(LabelName.of_literal("a"), int()),
            labeled(LabelName.of_literal("a"), string()),
          ]),
          FIError.(
            Exp.(
              asc(
                tuple_entries([
                  labeled(LabelName.of_literal("a"), empty_hole()),
                ]),
                Typ.(
                  prod_entries([
                    labeled(
                      ~label_ann=duplicate_a,
                      LabelName.of_literal("a"),
                      int(),
                    ),
                    labeled(
                      ~label_ann=duplicate_a,
                      LabelName.of_literal("a"),
                      string(),
                    ),
                  ])
                ),
              )
            )
          ),
        );
      },
    ),
    test_case(
      "Duplicate label leaves non-labeled unaffected",
      `Quick,
      () => {
        let duplicate_a: option(issue) =
          Some(
            Marks([
              DuplicateLabel(
                LabelName.of_literal("a"),
                computed(FTemp.Typ.label(LabelName.of_literal("a"))),
              ),
            ]),
          );
        annotated_tree_test(
          "? : (a=Int, a=String, Float)",
          Typ.prod_entries([
            labeled(LabelName.of_literal("a"), int()),
            labeled(LabelName.of_literal("a"), string()),
            Unlabeled(float()),
          ]),
          FIError.(
            Exp.(
              asc(
                empty_hole(),
                Typ.(
                  prod_entries([
                    labeled(
                      ~label_ann=duplicate_a,
                      LabelName.of_literal("a"),
                      int(),
                    ),
                    labeled(
                      ~label_ann=duplicate_a,
                      LabelName.of_literal("a"),
                      string(),
                    ),
                    Unlabeled(float()),
                  ])
                ),
              )
            )
          ),
        );
      },
    ),
  ]
  @ TupleExtension.tests
  @ ProductProjection.tests
  @ ExplicitlyUnlabeledTuples.tests,
);
