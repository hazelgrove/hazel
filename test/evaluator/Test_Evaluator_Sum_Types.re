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
          "A",
          Some(
            Some(
              Typ.(
                sum([
                  Variant("A", ConstructorMap.empty_variant_ann, None),
                  Variant("B", ConstructorMap.empty_variant_ann, None),
                  Variant("C", ConstructorMap.empty_variant_ann, None),
                ])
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
            "A",
            Some(
              Some(
                Typ.(
                  sum([
                    Variant("A", ConstructorMap.empty_variant_ann, None),
                    Variant("B", ConstructorMap.empty_variant_ann, None),
                  ])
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
            Typ.rec_(
              TPat.var("X"),
              Typ.sum([
                Variant(
                  "A",
                  ConstructorMap.empty_variant_ann,
                  Some(Typ.var("X")),
                ),
              ]),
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
            "A",
            Some(
              Some(
                Typ.(
                  sum([
                    Variant("A", ConstructorMap.empty_variant_ann, None),
                    Variant("B", ConstructorMap.empty_variant_ann, None),
                  ])
                ),
              ),
            ),
          ),
          Typ.(
            sum([
              Variant("A", ConstructorMap.empty_variant_ann, None),
              Variant("C", ConstructorMap.empty_variant_ann, None),
            ])
          ),
        ),
        elaborate(parse_exp({|A : (+A +B) : (+A +C)|})),
      )
    }),
    test_case("Invalid constructor match", `Quick, () => {
      evaluation_test(
        "let T = 1 in ?",
        let_(Pat.(constructor("T", Some(None))), int(1), empty_hole()),
        elaborate(
          let_(Pat.(constructor("T", Some(None))), int(1), empty_hole()),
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
                  "B",
                  Some(
                    Some(
                      Typ.(
                        arrow(
                          unknown(Hole(EmptyHole)),
                          sum([
                            Variant(
                              "B",
                              ConstructorMap.empty_variant_ann,
                              Some(unknown(Hole(EmptyHole))),
                            ),
                          ]),
                        )
                      ),
                    ),
                  ),
                ),
                Typ.(
                  sum([
                    Variant(
                      "B",
                      ConstructorMap.empty_variant_ann,
                      Some(unknown(Hole(EmptyHole))),
                    ),
                  ])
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
            asc(
              constructor(
                "On",
                Some(
                  Some(
                    Typ.sum([
                      Variant("On", ConstructorMap.empty_variant_ann, None),
                    ]),
                  ),
                ),
              ),
              Typ.(list(unknown(SynSwitch))),
            ),
            empty_hole(),
          ),
          elaborate(parse_exp("type g = + On in let [] = On in")),
        );
        evaluation_test(
          "Indet when unboxing constructor as cons",
          let_(
            Pat.(cons(wild(), list_lit([]))),
            asc(
              constructor(
                "B",
                Some(
                  Some(
                    Typ.sum([
                      Variant("B", ConstructorMap.empty_variant_ann, None),
                    ]),
                  ),
                ),
              ),
              Typ.(list(unknown(SynSwitch))),
            ),
            empty_hole(),
          ),
          elaborate(parse_exp("let (_:: []) = type y = + B in B in ?")),
        );
        evaluation_test(
          "Indet when unboxing constructor as bool",
          if_(
            asc(
              /* It is under a cast to its own type. */
              asc(
                constructor(
                  "B",
                  Some(
                    Some(
                      Typ.(
                        arrow(
                          float(),
                          sum([
                            Variant(
                              "B",
                              ConstructorMap.empty_variant_ann,
                              Some(float()),
                            ),
                          ]),
                        )
                      ),
                    ),
                  ),
                ),
                Typ.(
                  arrow(
                    float(),
                    sum([
                      Variant(
                        "B",
                        ConstructorMap.empty_variant_ann,
                        Some(float()),
                      ),
                    ]),
                  )
                ),
              ),
              Typ.bool(),
            ),
            bool(false),
            asc(constructor("A", Some(None)), Typ.bool()),
          ),
          elaborate(
            parse_exp("type y = + B(Float) in if B then false else A"),
          ),
        );
        evaluation_test(
          "Indet when unboxing constructor as tuple",
          let_(
            Pat.tuple([]),
            asc(
              constructor(
                "A",
                Some(
                  Some(
                    Typ.sum([
                      Variant("A", ConstructorMap.empty_variant_ann, None),
                    ]),
                  ),
                ),
              ),
              Typ.(prod([])),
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
              "B",
              Some(
                Some(Typ.(poly(TPat.empty_hole(), unknown(SynSwitch)))),
              ),
            ),
            Typ.unknown(Hole(EmptyHole)),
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
                "A",
                Some(
                  Some(
                    Typ.(
                      arrow(
                        float(),
                        sum([
                          Variant(
                            "A",
                            ConstructorMap.empty_variant_ann,
                            Some(float()),
                          ),
                        ]),
                      )
                    ),
                  ),
                ),
              )
            ),
            var("a"),
            int(0),
          ),
          elaborate(parse_exp("type x = + A(Float) in let A = a in 0")),
        );
        evaluation_test(
          {|Indet when unboxing constructor as string|},
          bin_op(
            String(Concat),
            string(""),
            asc(
              constructor(
                "A",
                Some(
                  Some(
                    Typ.sum([
                      Variant("A", ConstructorMap.empty_variant_ann, None),
                    ]),
                  ),
                ),
              ),
              Typ.string(),
            ),
          ),
          elaborate(parse_exp({|type y = + A in ""++A|})),
        );
        evaluation_test(
          "Indet when unboxing constructor as int",
          un_op(
            Int(Minus),
            asc(
              constructor(
                "A",
                Some(
                  Some(
                    Typ.sum([
                      Variant("A", ConstructorMap.empty_variant_ann, None),
                    ]),
                  ),
                ),
              ),
              Typ.int(),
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
    /* In each, the branches meet at a type known by an alias, and the branch
       that runs has type ?, so statics casts it to that type. */
    test_case("A branch cast to an alias of a sum is matched", `Quick, () =>
      parse_and_evaluate_test(
        "2",
        "type T = A + B(Int) in let u : ? = B(2) in case (if true then u else A) | B(y) => y | A => 0 end",
      )
    ),
    test_case("A branch cast to a builtin sum is matched", `Quick, () =>
      parse_and_evaluate_test(
        "2",
        "let u : ? = Some(2) in case (case 1 | 1 => u | _ => None end) | Some(y) => y | None => 0 end",
      )
    ),
    test_case(
      "A branch cast to a recursive builtin sum is matched", `Quick, () =>
      parse_and_evaluate_test(
        "2",
        "let u : ? = Int(2) in case (if true then u else Bool(true)) | Int(y) => y | _ => 0 end",
      )
    ),
    test_case(
      "A color builtin's result cast to ColorValue is matched", `Quick, () =>
      parse_and_evaluate_test(
        "(50., 0.)",
        {|let alpha = fun (c : ColorValue) -> case c | Fade(_, a) => a | _ => 0. end in
          let u : ? = color_with_lightness(Transparent, 50.) in
          (
            alpha(color_fade(Transparent, 50.)),
            alpha(if true then u else Oklch(1., 0., 0.))
          )|},
      )
    ),
    test_case("List elements cast to a builtin sum are matched", `Quick, () =>
      parse_and_evaluate_test(
        "(2, 3)",
        {|let u : ? = Some(2) in
          let us : ? = [Some(3)] in
          (
            case [None, u] | [_, Some(y)] => y | _ => 0 end,
            case None :: us | [_, Some(y)] => y | _ => 0 end
          )|},
      )
    ),
    test_case("A branch cast to an alias of a function is applied", `Quick, () =>
      parse_and_evaluate_test(
        "3",
        "type F = Int -> Int in let f : F = fun x -> x in let u : ? = fun x -> x + 1 in (if true then u else f)(2)",
      )
    ),
    test_case(
      "A constructor lifted into a singleton labeled tuple is matched",
      `Quick,
      () =>
      parse_and_evaluate_test(
        "2",
        "let x : (a=(+A+B)) = B in case x | B => 2 | A => 1 end",
      )
    ),
    test_case(
      "A constructor application lifted into a singleton labeled tuple",
      `Quick,
      () =>
      parse_and_evaluate_test(
        "1",
        "let x : (a=(+A(Int))) = A(1) in case x.a | A(n) => n end",
      )
    ),
    test_case(
      "A constructor application shadowing a module is lifted under a singleton label",
      `Quick,
      () =>
      parse_and_evaluate_test(
        "1",
        "module M = { let a = 1 } in type t = +M in let y : (a=(+M(Int))) = M(1) in case y.a | M(n) => n end",
      )
    ),
    test_case(
      "A partial constructor application with different outer arity is lifted under a singleton label",
      `Quick,
      () =>
      parse_and_evaluate_test(
        "3",
        "type t = +A(Int) in let f : (a=(Int -> (+A(Int, Int)))) = A(1, _) in case f.a(2) | A(x, y) => x + y end",
      )
    ),
  ],
);
