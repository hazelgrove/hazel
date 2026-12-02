open Alcotest;
open Language;
open Test_Evaluator_Prelude;
open IdTagged.FreshGrammar;
open Exp;

let tests = (
  "Evaluator.SumTypes",
  [
    test_case("Ascribed constructor", `Quick, () => {
      evaluation_test(
        {|A :(+A +B +C)|},
        constructor(
          Constructor.of_literal("A"),
          Some(
            Some(
              Language.Typ.compute(
                Language.Ctx.empty,
                Typ.(
                  sum([
                    Variant(
                      Constructor.of_literal("A"),
                      ConstructorMap.empty_variant_ann,
                      None,
                    ),
                    Variant(
                      Constructor.of_literal("B"),
                      ConstructorMap.empty_variant_ann,
                      None,
                    ),
                    Variant(
                      Constructor.of_literal("C"),
                      ConstructorMap.empty_variant_ann,
                      None,
                    ),
                  ])
                ),
              ),
            ),
          ),
        ),
        elaborate(parse_exp({|A :(+A +B +C)|})),
      )
    }),
    test_case(
      "Constructors can pass through consistent ascriptions",
      `Quick,
      () => {
        evaluation_test(
          {|A : (+A +B) : (+A + ?)|},
          constructor(
            Constructor.of_literal("A"),
            Some(
              Some(
                Language.Typ.compute(
                  Language.Ctx.empty,
                  Typ.(
                    sum([
                      Variant(
                        Constructor.of_literal("A"),
                        ConstructorMap.empty_variant_ann,
                        None,
                      ),
                      Variant(
                        Constructor.of_literal("B"),
                        ConstructorMap.empty_variant_ann,
                        None,
                      ),
                    ])
                  ),
                ),
              ),
            ),
          ),
          elaborate(parse_exp({|A : (+A +B) : (+A + ?)|})),
        );
        evaluation_test(
          "Ascriptions don't do unnecessary unrolling",
          asc(
            empty_hole(),
            Language.Typ.compute(
              Language.Ctx.empty,
              Typ.rec_(
                TPat.var(TypVar.of_literal("X")),
                Typ.sum([
                  Variant(
                    Constructor.of_literal("A"),
                    ConstructorMap.empty_variant_ann,
                    Some(Typ.var(TypVar.of_literal("X"))),
                  ),
                ]),
              ),
            ),
          ),
          elaborate(
            parse_exp("(if true then ? else ?) : (rec X -> + A(X))"),
          ),
        );
      },
    ),
    test_case(
      "Constructors don't pass through inconsistent ascriptions", `Quick, () => {
      evaluation_test(
        {|A : (+A +B) : (+A +C)|},
        asc(
          constructor(
            Constructor.of_literal("A"),
            Some(
              Some(
                Language.Typ.compute(
                  Language.Ctx.empty,
                  Typ.(
                    sum([
                      Variant(
                        Constructor.of_literal("A"),
                        ConstructorMap.empty_variant_ann,
                        None,
                      ),
                      Variant(
                        Constructor.of_literal("B"),
                        ConstructorMap.empty_variant_ann,
                        None,
                      ),
                    ])
                  ),
                ),
              ),
            ),
          ),
          Language.Typ.compute(
            Language.Ctx.empty,
            Typ.(
              sum([
                Variant(
                  Constructor.of_literal("A"),
                  ConstructorMap.empty_variant_ann,
                  None,
                ),
                Variant(
                  Constructor.of_literal("C"),
                  ConstructorMap.empty_variant_ann,
                  None,
                ),
              ])
            ),
          ),
        ),
        elaborate(parse_exp({|A : (+A +B) : (+A +C)|})),
      )
    }),
    test_case("Invalid constructor match", `Quick, () => {
      evaluation_test(
        "let T = 1 in ?",
        let_(
          Pat.(
            constructor(
              Constructor.of_literal("T"),
              Some(
                Some(
                  Language.Typ.compute(
                    Language.Ctx.empty,
                    Typ.sum([
                      Variant(
                        Constructor.of_literal("T"),
                        ConstructorMap.empty_variant_ann,
                        None,
                      ),
                      BadEntry(Typ.unknown(Internal)),
                    ]),
                  ),
                ),
              ),
            )
          ),
          int(1),
          empty_hole(),
        ),
        elaborate(
          Language.Readback.exp(
            let_(
              Pat.(constructor(Constructor.of_literal("T"), Some(None))),
              int(1),
              empty_hole(),
            ),
          )
          |> Option.value_exn,
        ),
      )
    }),
    test_case(
      "Historical unboxing failures",
      `Quick,
      () => {
        evaluation_test(
          "Indet when unboxing constructor with payload without payload",
          let_(
            Pat.(
              asc(
                constructor(
                  Constructor.of_literal("B"),
                  Some(
                    Some(
                      Language.Typ.compute(
                        Language.Ctx.empty,
                        Typ.(
                          arrow(
                            unknown(Hole(EmptyHole)),
                            sum([
                              Variant(
                                Constructor.of_literal("B"),
                                ConstructorMap.empty_variant_ann,
                                Some(unknown(Hole(EmptyHole))),
                              ),
                            ]),
                          )
                        ),
                      ),
                    ),
                  ),
                ),
                Language.Typ.compute(
                  Language.Ctx.empty,
                  Typ.(
                    sum([
                      Variant(
                        Constructor.of_literal("B"),
                        ConstructorMap.empty_variant_ann,
                        Some(unknown(Hole(EmptyHole))),
                      ),
                    ])
                  ),
                ),
              )
            ),
            empty_hole(),
            empty_hole(),
          ),
          elaborate(parse_exp("let B : (+B(?)) = ? in ?")),
        );
        evaluation_test(
          "Indet when unboxing constructor as list",
          let_(
            Pat.list_lit([]),
            constructor(
              Constructor.of_literal("On"),
              Some(
                Some(
                  Language.Typ.compute(
                    Language.Ctx.empty,
                    Typ.(list(unknown(SynSwitch))),
                  ),
                ),
              ),
            ), // This type on the constructor can't be right
            empty_hole(),
          ),
          elaborate(parse_exp("type g = + On in let [] = On in")),
        );
        evaluation_test(
          "Indet when unboxing constructor as cons",
          let_(
            Pat.(cons(wild(), list_lit([]))),
            constructor(
              Constructor.of_literal("B"),
              Some(
                Some(
                  Language.Typ.compute(
                    Language.Ctx.empty,
                    Typ.(list(unknown(SynSwitch))),
                  ),
                ),
              ),
            ), // This type on the constructor can't be right
            empty_hole(),
          ),
          elaborate(parse_exp("let (_:: []) = type y = + B in B in ?")),
        );
        evaluation_test(
          "Indet when unboxing constructor as bool",
          if_(
            constructor(
              Constructor.of_literal("B"),
              Some(Some(Ty.atom(Bool))),
            ),
            asc(
              bool(false),
              Language.Typ.compute(
                Language.Ctx.empty,
                Typ.unknown(SynSwitch),
              ),
            ),
            asc(
              constructor(Constructor.of_literal("A"), Some(None)),
              Language.Typ.compute(
                Language.Ctx.empty,
                Typ.unknown(SynSwitch),
              ),
            ),
          ),
          elaborate(
            parse_exp("type y = + B(Float) in if B then false else A"),
          ),
        );
        evaluation_test(
          "Indet when unboxing constructor as tuple",
          let_(
            Pat.tuple([]),
            constructor(
              Constructor.of_literal("A"),
              Some(
                Some(
                  Language.Typ.compute(Language.Ctx.empty, Typ.(prod([]))),
                ),
              ),
            ),
            empty_hole(),
          ),
          elaborate(parse_exp("let () = type x = + A in A in ?")),
        );
        evaluation_test(
          ~ignore_constructor_types=true,
          "Indet when unboxing constructor as typfun",
          typ_ap(
            constructor(
              Constructor.of_literal("B"),
              Some(
                Some(
                  Language.Typ.compute(
                    Language.Ctx.empty,
                    Typ.(poly(TPat.empty_hole(), unknown(SynSwitch))),
                  ),
                ),
              ),
            ),
            Language.Typ.compute(
              Language.Ctx.empty,
              Typ.unknown(Hole(EmptyHole)),
            ),
          ),
          elaborate(
            parse_exp("type y = + B in case true | a => B end @<?>"),
          ),
        );
        evaluation_test(
          "Indet when unboxing constructor as float",
          let_(
            Pat.(
              constructor(
                Constructor.of_literal("A"),
                Some(
                  Some(
                    Language.Typ.compute(
                      Language.Ctx.empty,
                      Typ.(
                        arrow(
                          float(),
                          sum([
                            Variant(
                              Constructor.of_literal("A"),
                              ConstructorMap.empty_variant_ann,
                              Some(float()),
                            ),
                          ]),
                        )
                      ),
                    ),
                  ),
                ),
              )
            ),
            var(Var.of_literal("a")),
            int(0),
          ),
          elaborate(parse_exp("type x = + A(Float) in let A = a in 0")),
        );
        evaluation_test(
          {|Indet when unboxing constructor as string|},
          bin_op(
            String(Concat),
            string(""),
            constructor(
              Constructor.of_literal("A"),
              Some(Some(Ty.atom(String))),
            ),
          ),
          elaborate(parse_exp({|type y = + A in ""++A|})),
        );
        evaluation_test(
          "Indet when unboxing constructor as int",
          un_op(
            Int(Minus),
            constructor(
              Constructor.of_literal("A"),
              Some(Some(Ty.atom(Int))),
            ),
          ),
          elaborate(parse_exp("type y = + A in -A")),
        );
      },
    ),
    test_case(
      "A constructor ascribed a sum under nested rec binders is matched",
      `Quick,
      () =>
      parse_and_evaluate_test(
        "1",
        "let f = fun (v : rec x -> rec y -> + A + B(y)) -> case v | A => 0 | B(_) => 1 end in f(B(A))",
      )
    ),
  ],
);
