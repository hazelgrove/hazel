open Language;
open Alcotest;
open Test_Statics_Prelude;
open TempGrammar;
open Typ;
module TupleExtension = {
  let tests = [
    fully_consistent_typecheck(
      "Tuple extension",
      {|(a=0, 1, b=2) ... (a=1, 3, c=4)|},
      Some(
        prod([
          tup_label(label("a"), int()),
          int(),
          tup_label(label("b"), int()),
          int(),
          tup_label(label("c"), int()),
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
        prod([
          tup_label(label("name"), string()),
          tup_label(label("age"), int()),
          tup_label(label("year"), int()),
          tup_label(label("month"), int()),
          tup_label(label("day"), int()),
        ]),
      ),
    ),
    test_case("Tuple extension with non-tuple args", `Quick, () =>
      annotated_tree_test("1 ... 2", unknown(Internal), ({tag}) =>
        IdTagged.FreshGrammar.(
          Exp.(
            tuple_extension(
              tag(Marks([TupleExtensionRequiresTuples]), int(1)),
              tag(Marks([TupleExtensionRequiresTuples]), int(2)),
            )
          )
        )
      )
    ),
    test_case("Tuple extension with hole", `Quick, () =>
      annotated_tree_test("? ... (3, 4)", unknown(Internal), _ =>
        IdTagged.FreshGrammar.(
          Exp.(tuple_extension(empty_hole(), tuple([int(3), int(4)])))
        )
      )
    ),
    test_case("Tuple extension with hole in label position", `Quick, () =>
      annotated_tree_test(
        "(?=1, 2) ... (3, 4)",
        prod([tup_label(empty_hole(), int()), int(), int(), int()]),
        _ =>
        IdTagged.FreshGrammar.(
          Exp.(
            tuple_extension(
              tuple([tup_label(empty_hole(), int(1))]),
              tuple([int(2), int(3), int(4)]),
            )
          )
        )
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
          prod([tup_label(label("a"), int()), string()]),
          label("a"),
        ),
      ),
    ),
    test_case("Inconsistent Type-level product projection", `Quick, () => {
      annotated_tree_test(
        {|type T = (a=Int, String) in "" : T.a |},
        Typ.(
          prod_projection(
            prod([tup_label(label("a"), int()), string()]),
            label("a"),
          )
        ),
        ({tag}) =>
        IdTagged.FreshGrammar.(
          Exp.(
            ty_alias(
              TPat.var("T"),
              Typ.(prod([tup_label(label("a"), int()), string()])),
              asc(
                tag(
                  TempGrammar.Typ.(
                    Marks([
                      ExpectationMismatch({
                        ana: prod_projection(var("T"), label("a")),
                        syn: string(),
                      }),
                    ])
                  ),
                  string(""),
                ),
                Typ.(prod_projection(var("T"), label("a"))),
              ),
            )
          )
        )
      )
    }),
    test_case("Missing label projection", `Quick, () => {
      annotated_tree_test(
        {|type T = (a=Int, String) in 1 : T.b |},
        prod_projection(
          prod([tup_label(label("a"), int()), string()]),
          label("b"),
        ),
        ({tag}) =>
        IdTagged.FreshGrammar.(
          Exp.(
            ty_alias(
              TPat.var("T"),
              Typ.(prod([tup_label(label("a"), int()), string()])),
              asc(
                int(1),
                Typ.(
                  prod_projection(
                    var("T"),
                    tag(
                      Marks([Mark.InvalidLabel("b", ["a"])]),
                      label("b"),
                    ),
                  )
                ),
              ),
            )
          )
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
    test_case("Marks are placed on elements", `Quick, () =>
      annotated_tree_test(
        {|(_=1) : (_=String)|},
        prod([tup_label(explicit_non_label(), string())]),
        ({tag}) =>
        IdTagged.FreshGrammar.(
          Exp.(
            asc(
              tag(
                TempGrammar.Typ.(
                  Marks([
                    ExpectationMismatch({
                      ana:
                        parens(
                          prod([tup_label(explicit_non_label(), string())]),
                        ),
                      syn: prod([tup_label(explicit_non_label(), int())]),
                    }),
                  ])
                ),
                tuple([
                  tag(
                    TempGrammar.Typ.(
                      Marks([
                        ExpectationMismatch({
                          ana: string(),
                          syn: int(),
                        }),
                      ])
                    ),
                    tup_label(
                      explicit_non_label(),
                      tag(
                        TempGrammar.Typ.(
                          Marks([
                            ExpectationMismatch({
                              ana: string(),
                              syn: int(),
                            }),
                          ])
                        ),
                        int(1),
                      ),
                    ),
                  ),
                ]),
              ),
              Typ.(
                parens(prod([tup_label(explicit_non_label(), string())]))
              ),
            )
          )
        )
      )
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
        Typ.prod([
          tup_label(label("a"), int()),
          tup_label(label("b"), int()),
        ]),
        ({tag}) =>
        IdTagged.FreshGrammar.(
          Exp.(
            let_(
              Pat.(var("x")),
              parens(tuple([int(1), int(2)])),
              let_(
                Pat.(
                  asc(
                    var("y"),
                    Typ.(
                      parens(
                        prod([
                          tup_label(label("a"), int()),
                          tup_label(label("b"), int()),
                        ]),
                      )
                    ),
                  )
                ),
                tag(
                  TempGrammar.Typ.(
                    Marks([
                      ExpectationMismatch({
                        ana:
                          parens(
                            prod([
                              tup_label(label("a"), int()),
                              tup_label(label("b"), int()),
                            ]),
                          ),
                        syn: prod([int(), int()]),
                      }),
                    ])
                  ),
                  var("x"),
                ),
                var("y"),
              ),
            )
          )
        )
      )
    }),
    fully_consistent_typecheck(
      "Assigning labeled tuple to variable",
      "let x = (l=32) in let y : (l=Int) = x in y",
      Some(prod([tup_label(label("l"), int())])),
    ),
    fully_consistent_typecheck(
      "Singleton Labeled Tuple ascription in let",
      "let x : (l=String) = (\"a\") in x",
      Some(prod([tup_label(label("l"), string())])),
    ),
    test_case(
      "Singleton Labeled Tuple ascription in let with wrong type should fail",
      `Quick,
      () => {
      annotated_tree_test(
        "let x : (l=String) = 1 in x",
        prod([tup_label(label("l"), string())]),
        ({tag}) =>
        IdTagged.FreshGrammar.(
          Exp.(
            let_(
              Pat.(
                asc(
                  var("x"),
                  Typ.(parens(prod([tup_label(label("l"), string())]))),
                )
              ),
              tag(
                TempGrammar.Typ.(
                  Marks([
                    ExpectationMismatch({
                      ana: string(),
                      syn: int(),
                    }),
                  ])
                ),
                int(1),
              ),
              var("x"),
            )
          )
        )
      )
    }),
    fully_consistent_typecheck(
      "Singleton Labeled Tuple with specified label",
      "let x : (l=String) = (l=\"a\") in x",
      Some(prod([tup_label(label("l"), string())])),
    ),
    fully_consistent_typecheck(
      "Labeled tuple with multiple labels",
      {|(l=32, l2="")|},
      Some(
        prod([
          tup_label(label("l"), int()),
          tup_label(label("l2"), string()),
        ]),
      ),
    ),
    fully_consistent_typecheck(
      "Let statement that adds labels during elaboration",
      {|let x : (name=String, age=Int)= ("Bob", 20) in x|},
      Some(
        prod([
          tup_label(label("name"), string()),
          tup_label(label("age"), int()),
        ]),
      ),
    ),
    fully_consistent_typecheck(
      "Duplicate singleton labels",
      {|let y : (l=(l=Int)) = (l=1) in y|},
      Some(
        prod([
          tup_label(
            label("l"),
            parens(prod([tup_label(label("l"), int())])),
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
      Some(prod([tup_label(label("a"), unknown(Hole(EmptyHole)))])),
    ),
    fully_consistent_typecheck(
      "nested different singleton labeled arguments",
      {|let x : (b=c=String) = b="" in x|},
      Some(
        prod([
          tup_label(label("b"), prod([tup_label(label("c"), string())])),
        ]),
      ),
    ),
    fully_consistent_typecheck(
      "nested different singleton labeled arguments",
      {|let x : (a=b=c=?) = b=? in x|},
      Some(
        prod([
          tup_label(
            label("a"),
            prod([
              tup_label(
                label("b"),
                prod([tup_label(label("c"), unknown(Hole(EmptyHole)))]),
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
        prod([
          tup_label(label("a"), int()),
          tup_label(label("b"), float()),
          string(),
        ]),
        ({tag}) =>
        IdTagged.FreshGrammar.(
          Exp.(
            asc(
              tag(
                Marks([
                  TupleLabelError({
                    malformed_labels: [],
                    duplicate_labels: [],
                    invalid_labels: ["z"],
                    typ:
                      TempGrammar.Typ.(
                        prod([
                          tup_label(label("a"), int()),
                          tup_label(label("b"), float()),
                          tup_label(label("z"), string()),
                        ])
                      ),
                  }),
                ]),
                parens(
                  tag(
                    Marks([
                      TupleLabelError({
                        malformed_labels: [],
                        duplicate_labels: [],
                        invalid_labels: ["z"],
                        typ:
                          TempGrammar.Typ.(
                            prod([
                              tup_label(label("a"), int()),
                              tup_label(label("b"), float()),
                              tup_label(label("z"), string()),
                            ])
                          ),
                      }),
                    ]),
                    tuple([
                      int(1),
                      float(1.2),
                      tag(
                        TempGrammar.Typ.(
                          Marks([
                            TupleLabelError({
                              malformed_labels: [],
                              duplicate_labels: [],
                              invalid_labels: ["z"],
                              typ: tup_label(label("z"), string()),
                            }),
                          ])
                        ),
                        tup_label(
                          tag(
                            Marks([InvalidLabel("z", ["a", "b"])]),
                            label("z"),
                          ),
                          string("hello"),
                        ),
                      ),
                    ]),
                  ),
                ),
              ),
              Typ.(
                parens(
                  prod([
                    tup_label(label("a"), int()),
                    tup_label(label("b"), float()),
                    string(),
                  ]),
                )
              ),
            )
          )
        )
      )
    }),
    test_case(
      "Duplicate label synthesis",
      `Quick,
      () => {
        let duplicate_a_tuple_exp_ann: issue =
          Marks([
            TupleLabelError({
              malformed_labels: [],
              duplicate_labels: ["a", "a"],
              invalid_labels: [],
              typ:
                TempGrammar.Typ.(
                  prod([tup_label(label("a"), unknown(Internal))])
                ),
            }),
          ]);
        let label_error: issue =
          Marks([DuplicateLabel("a", TempGrammar.Typ.label("a"))]);
        let tup_label_error = (typ): issue =>
          TempGrammar.Typ.(
            Marks([
              TupleLabelError({
                malformed_labels: [],
                duplicate_labels: ["a"],
                invalid_labels: [],
                typ: tup_label(label("a"), typ),
              }),
            ])
          );
        annotated_tree_test(
          {|(a="hello", a=3)|},
          prod([tup_label(label("a"), unknown(Internal))]),
          ({tag}) =>
          IdTagged.FreshGrammar.(
            Exp.(
              tag(
                duplicate_a_tuple_exp_ann,
                parens(
                  tag(
                    duplicate_a_tuple_exp_ann,
                    tuple([
                      tag(
                        tup_label_error(TempGrammar.Typ.string()),
                        tup_label(
                          tag(label_error, label("a")),
                          string("hello"),
                        ),
                      ),
                      tag(
                        tup_label_error(TempGrammar.Typ.int()),
                        tup_label(tag(label_error, label("a")), int(3)),
                      ),
                    ]),
                  ),
                ),
              )
            )
          )
        );
      },
    ),
    inconsistent_typecheck(
      "Repeated label ascribed to a labeled tuple type",
      parse_exp({|((a=1, a=2) : (a=Int, b=Int))|}),
    ),
    test_case("Bad label projection", `Quick, () => {
      annotated_tree_test({|(1, 2) . 1|}, unknown(Internal), ({tag}) =>
        IdTagged.FreshGrammar.(
          Exp.(
            tag(
              Marks([
                BadLabel(
                  Exp(TempGrammar.Exp.(multi_hole([Exp(int(1))]))),
                ),
              ]),
              dot(
                tuple([int(1), int(2)]),
                tag(Marks([IsMulti]), multi_hole([Exp(int(1))])),
              ),
            )
          )
        )
      )
    }),
    test_case("Singleton Bad label synthesis", `Quick, () => {
      annotated_tree_test(
        {|(1="hello")|},
        prod([tup_label(unknown(Internal), string())]),
        ({tag}) =>
        IdTagged.FreshGrammar.(
          Exp.(
            tag(
              TempGrammar.(
                Marks([
                  TupleLabelError({
                    malformed_labels: [
                      Exp.(Exp(multi_hole([Exp(label("1"))]))),
                    ],
                    duplicate_labels: [],
                    invalid_labels: [],
                    typ:
                      Typ.(prod([tup_label(unknown(Internal), string())])),
                  }),
                ])
              ),
              parens(
                tag(
                  TempGrammar.(
                    Marks([
                      TupleLabelError({
                        malformed_labels: [
                          Exp.(Exp(multi_hole([Exp(label("1"))]))),
                        ],
                        duplicate_labels: [],
                        invalid_labels: [],
                        typ:
                          Typ.(
                            prod([tup_label(unknown(Internal), string())])
                          ),
                      }),
                    ])
                  ),
                  tuple([
                    tag(
                      TempGrammar.(
                        Marks([
                          TupleLabelError({
                            malformed_labels: [
                              Exp.(Exp(multi_hole([Exp(label("1"))]))),
                            ],
                            duplicate_labels: [],
                            invalid_labels: [],
                            typ:
                              Typ.(tup_label(unknown(Internal), string())),
                          }),
                        ])
                      ),
                      tup_label(
                        tag(
                          Marks([
                            IsMulti,
                            BadLabel(
                              Exp(
                                TempGrammar.Exp.(
                                  multi_hole([Exp(label("1"))])
                                ),
                              ),
                            ),
                          ]),
                          multi_hole([
                            Exp(
                              tag(
                                Marks([UnexpectedLabelSort("1")]),
                                label(
                                  // Has UnexpectedLabelSort because the label is wrapped in a multi-hole
                                  "1",
                                ),
                              ),
                            ),
                          ]),
                        ),
                        string("hello"),
                      ),
                    ),
                  ]),
                ),
              ),
            )
          )
        )
      )
    }),
    test_case("Bad label synthesis", `Quick, () => {
      annotated_tree_test(
        {|(1="hello", a=3)|},
        prod([
          tup_label(unknown(Internal), string()),
          tup_label(label("a"), int()),
        ]),
        ({tag}) =>
        IdTagged.FreshGrammar.(
          Exp.(
            tag(
              TempGrammar.(
                Marks([
                  TupleLabelError({
                    malformed_labels: [
                      Exp.(Exp(multi_hole([Exp(int(1))]))),
                    ],
                    duplicate_labels: [],
                    invalid_labels: [],
                    typ:
                      Typ.(
                        prod([
                          tup_label(unknown(Internal), string()),
                          tup_label(label("a"), int()),
                        ])
                      ),
                  }),
                ])
              ),
              parens(
                tag(
                  TempGrammar.(
                    Marks([
                      TupleLabelError({
                        malformed_labels: [
                          Exp.(Exp(multi_hole([Exp(int(1))]))),
                        ],
                        duplicate_labels: [],
                        invalid_labels: [],
                        typ:
                          Typ.(
                            prod([
                              tup_label(unknown(Internal), string()),
                              tup_label(label("a"), int()),
                            ])
                          ),
                      }),
                    ])
                  ),
                  tuple([
                    tag(
                      TempGrammar.(
                        Marks([
                          TupleLabelError({
                            malformed_labels: [
                              Exp.(Exp(multi_hole([Exp(int(1))]))),
                            ],
                            duplicate_labels: [],
                            invalid_labels: [],
                            typ:
                              Typ.(tup_label(unknown(Internal), string())),
                          }),
                        ])
                      ),
                      tup_label(
                        tag(
                          Marks([
                            IsMulti,
                            BadLabel(
                              Exp(
                                TempGrammar.Exp.(multi_hole([Exp(int(1))])),
                              ),
                            ),
                          ]),
                          multi_hole([Exp(int(1))]),
                        ),
                        string("hello"),
                      ),
                    ),
                    tup_label(label("a"), int(3)),
                  ]),
                ),
              ),
            )
          )
        )
      )
    }),
    test_case("Extra Label", `Quick, () => {
      annotated_tree_test(
        {|let extra_label : (Int, a=String) = (c=1, a="hello") in true|},
        bool(),
        ({tag}) =>
        IdTagged.FreshGrammar.(
          Exp.(
            let_(
              Pat.(
                asc(
                  tag(
                    Warnings([Pat(UnusedVar("extra_label"))]),
                    var("extra_label"),
                  ),
                  Typ.(
                    parens(prod([int(), tup_label(label("a"), string())]))
                  ),
                )
              ),
              tag(
                Marks([
                  TupleLabelError({
                    malformed_labels: [],
                    duplicate_labels: [],
                    invalid_labels: ["c"],
                    typ:
                      TempGrammar.Typ.(
                        prod([
                          tup_label(label("c"), int()),
                          tup_label(label("a"), string()),
                        ])
                      ),
                  }),
                ]),
                parens(
                  tag(
                    Marks([
                      TupleLabelError({
                        malformed_labels: [],
                        duplicate_labels: [],
                        invalid_labels: ["c"],
                        typ:
                          TempGrammar.Typ.(
                            prod([
                              tup_label(label("c"), int()),
                              tup_label(label("a"), string()),
                            ])
                          ),
                      }),
                    ]),
                    tuple([
                      {
                        tag(
                          Marks([
                            TupleLabelError({
                              malformed_labels: [],
                              duplicate_labels: [],
                              invalid_labels: ["c"],
                              typ:
                                TempGrammar.Typ.(
                                  tup_label(label("c"), int())
                                ),
                            }),
                          ]),
                          tup_label(
                            tag(
                              Marks([InvalidLabel("c", ["a"])]),
                              label("c"),
                            ),
                            int(1),
                          ),
                        );
                      },
                      tup_label(label("a"), string("hello")),
                    ]),
                  ),
                ),
              ),
              bool(true),
            )
          )
        )
      )
    }),
    test_case("tuple ascribed to non-tuple", `Quick, () => {
      annotated_tree_test(
        {|(a=1, b=2) : Int|}, TempGrammar.Typ.int(), ({tag}) =>
        IdTagged.FreshGrammar.(
          Exp.(
            asc(
              tag(
                Marks([
                  ExpectationMismatch({
                    ana: TempGrammar.Typ.int(),
                    syn:
                      TempGrammar.Typ.(
                        prod([
                          tup_label(label("a"), int()),
                          tup_label(label("b"), int()),
                        ])
                      ),
                  }),
                ]),
                parens(
                  tag(
                    Marks([
                      ExpectationMismatch({
                        ana: TempGrammar.Typ.int(),
                        syn:
                          TempGrammar.Typ.(
                            prod([
                              tup_label(label("a"), int()),
                              tup_label(label("b"), int()),
                            ])
                          ),
                      }),
                    ]),
                    tuple([
                      tup_label(label("a"), int(1)),
                      tup_label(label("b"), int(2)),
                    ]),
                  ),
                ),
              ),
              Typ.int(),
            )
          )
        )
      )
    }),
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
    test_case("Label not in tuple", `Quick, () => {
      annotated_tree_test({|'a'|}, unknown(Internal), ({tag}) =>
        IdTagged.FreshGrammar.(
          Exp.(tag(Marks([UnexpectedLabelSort("a")]), label("a")))
        )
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
        let duplicate_a_label_exp_ann: issue =
          Marks([DuplicateLabel("a", TempGrammar.Typ.label("a"))]);
        let tup_label_error: issue =
          Typ.(
            Marks([
              TupleLabelError({
                malformed_labels: [],
                duplicate_labels: ["a"],
                invalid_labels: [],
                typ: tup_label(label("a"), int()),
              }),
            ])
          );
        annotated_tree_test(
          {|((a=1,a=2), 3)|},
          prod([prod([tup_label(label("a"), unknown(Internal))]), int()]),
          ({tag}) =>
          IdTagged.FreshGrammar.(
            Exp.(
              tuple([
                tag(
                  TempGrammar.Typ.(
                    Marks([
                      TupleLabelError({
                        malformed_labels: [],
                        duplicate_labels: ["a", "a"],
                        invalid_labels: [],
                        typ:
                          prod([tup_label(label("a"), unknown(Internal))]),
                      }),
                    ])
                  ),
                  tuple([
                    tag(
                      tup_label_error,
                      tup_label(
                        tag(duplicate_a_label_exp_ann, label("a")),
                        int(1),
                      ),
                    ),
                    tag(
                      tup_label_error,
                      tup_label(
                        tag(duplicate_a_label_exp_ann, label("a")),
                        int(2),
                      ),
                    ),
                  ]),
                ),
                int(3),
              ])
            )
          )
        );
      },
    ),
    test_case(
      "Duplicate labels in patterns collapse duplicates",
      `Quick,
      () => {
        let duplicate_a_tuple_pat_ann: issue =
          Marks([
            TupleLabelError({
              malformed_labels: [],
              duplicate_labels: ["a", "a"],
              invalid_labels: [],
              typ:
                TempGrammar.Typ.(
                  prod([tup_label(label("a"), unknown(Internal))])
                ),
            }),
          ]);
        let single_duplicate_a_pat_ann: issue =
          Marks([
            TupleLabelError({
              malformed_labels: [],
              duplicate_labels: ["a"],
              invalid_labels: [],
              typ:
                TempGrammar.Typ.(tup_label(label("a"), unknown(Internal))),
            }),
          ]);
        let duplicate_a_label_pat_ann: issue =
          Marks([DuplicateLabel("a", TempGrammar.Typ.label("a"))]);
        annotated_tree_test(
          {|fun (a=a, a=b) -> 1|},
          arrow(prod([tup_label(label("a"), unknown(Internal))]), int()),
          ({tag}) =>
          IdTagged.FreshGrammar.(
            Exp.(
              fn(
                Pat.(
                  tag(
                    duplicate_a_tuple_pat_ann,
                    parens(
                      tag(
                        duplicate_a_tuple_pat_ann,
                        tuple([
                          tag(
                            single_duplicate_a_pat_ann,
                            tup_label(
                              tag(duplicate_a_label_pat_ann, label("a")),
                              tag(
                                Warnings([Pat(UnusedVar("a"))]),
                                var("a"),
                              ),
                            ),
                          ),
                          tag(
                            single_duplicate_a_pat_ann,
                            tup_label(
                              tag(duplicate_a_label_pat_ann, label("a")),
                              tag(
                                Warnings([Pat(UnusedVar("b"))]),
                                var("b"),
                              ),
                            ),
                          ),
                        ]),
                      ),
                    ),
                  )
                ),
                int(1),
                None,
                None,
              )
            )
          )
        );
      },
    ),
    test_case("Duplicate labels in type", `Quick, () => {
      annotated_tree_test(
        "(a=?) : (a=Int, a=String)",
        Typ.prod([
          tup_label(label("a"), int()),
          tup_label(label("a"), string()),
        ]),
        ({tag}) =>
        IdTagged.FreshGrammar.(
          Exp.(
            asc(
              tuple([tup_label(label("a"), empty_hole())]),
              Typ.(
                prod([
                  tup_label(
                    tag(
                      Marks([
                        Mark.DuplicateLabel("a", TempGrammar.Typ.label("a")),
                      ]),
                      label("a"),
                    ),
                    int(),
                  ),
                  tup_label(
                    tag(
                      Marks([
                        Mark.DuplicateLabel("a", TempGrammar.Typ.label("a")),
                      ]),
                      label("a"),
                    ),
                    string(),
                  ),
                ])
              ),
            )
          )
        )
      )
    }),
    test_case("Duplicate label leaves non-labeled unaffected", `Quick, () => {
      annotated_tree_test(
        "? : (a=Int, a=String, Float)",
        Typ.prod([
          tup_label(label("a"), int()),
          tup_label(label("a"), string()),
          float(),
        ]),
        ({tag}) =>
        IdTagged.FreshGrammar.(
          Exp.(
            asc(
              empty_hole(),
              Typ.(
                prod([
                  tup_label(
                    tag(
                      Marks([
                        Mark.DuplicateLabel("a", TempGrammar.Typ.label("a")),
                      ]),
                      label("a"),
                    ),
                    int(),
                  ),
                  tup_label(
                    tag(
                      Marks([
                        Mark.DuplicateLabel("a", TempGrammar.Typ.label("a")),
                      ]),
                      label("a"),
                    ),
                    string(),
                  ),
                  float(),
                ])
              ),
            )
          )
        )
      )
    }),
  ]
  @ TupleExtension.tests
  @ ProductProjection.tests
  @ ExplicitlyUnlabeledTuples.tests,
);
