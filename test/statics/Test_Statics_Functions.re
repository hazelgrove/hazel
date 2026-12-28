open Alcotest;
open Test_Statics_Prelude;
open FTemp;
open Typ;

let tests = (
  "Statics.Functions",
  [
    test_case(
      "Partial application marks invalid and duplicate labels",
      `Quick,
      () => {
        open Language;
        let check_labels = (code, expected) => {
          let infos = statics(parse_exp(code));
          let actual =
            Id.Map.data(infos)
            |> List.filter_map(
                 ~f=
                   fun
                   | Info.InfoLabel({ user_term, marks, _ })
                       when !List.is_empty(marks) =>
                     Some((
                       Option.value_exn(Label.name(user_term)),
                       Marks(marks),
                     ))
                   | _ => None,
               );
          check(
            Alcotest.list(pair(Alcotest.string, testable_issue)),
            "label diagnostics",
            expected,
            actual,
          );
        };
        check_labels(
          "let f = fun (a=x : Int, b=y : Int) -> x in f(c=_, b=2)(1)",
          [("c", Marks([Mark.InvalidLabel("c", ["a", "b"])]))],
        );
        check_labels(
          "let f = fun (a=x : Int, b=y : Int) -> x in f(a=_, a=2)",
          [
            (
              "a",
              Marks([
                Mark.DuplicateLabel(
                  "a",
                  IdTagged.FreshGrammar.Typ.label("a"),
                ),
              ]),
            ),
            (
              "a",
              Marks([
                Mark.DuplicateLabel(
                  "a",
                  IdTagged.FreshGrammar.Typ.label("a"),
                ),
              ]),
            ),
          ],
        );
      },
    ),
    fully_consistent_typecheck(
      "Deferred labeled arguments align with parameter types",
      "let f = fun (a=x : Int, b=y : String) -> x in f(b=_, a=1)",
      Some(arrow(prod_entries([labeled("b", string())]), int())),
    ),
    fully_consistent_typecheck(
      "Multiple deferred labels are taken in the order written",
      "let f = fun (a=x : Int, b=y : String) -> x in f(b=_, a=_)",
      Some(
        arrow(
          prod_entries([labeled("b", string()), labeled("a", int())]),
          int(),
        ),
      ),
    ),
    fully_consistent_typecheck(
      "Single deferred labeled argument has a labeled domain",
      "let f = fun (a=x : Int, b=y : Int) -> x in f(_, 2)",
      Some(arrow(prod_entries([labeled("a", int())]), int())),
    ),
    fully_consistent_typecheck(
      "But not where a function of an argument without a label is expected",
      "let f = fun (a=x : Int, b=y : Int) -> x in let g : Int -> Int = f(a=_, b=2) in g",
      Some(arrow(int(), int())),
    ),
    fully_consistent_typecheck(
      "Multiple deferred labeled arguments have a labeled domain",
      "let f = fun (a=x : Int, b=y : Int) -> x in f(a=_, b=_)",
      Some(
        arrow(
          prod_entries([labeled("a", int()), labeled("b", int())]),
          int(),
        ),
      ),
    ),
    fully_consistent_typecheck(
      "A single deferred argument of unknown type",
      "let f = fun (x : Int, y : ?) -> x in f(1, _)",
      Some(arrow(unknown(Hole(EmptyHole)), int())),
    ),
    fully_consistent_typecheck(
      "Function with unknown param",
      "fun x -> 4 + 5",
      Some(Typ.(arrow(unknown(Internal), int()))),
    ),
    fully_consistent_typecheck(
      "Function with known param",
      "fun x : Int -> 4 + 5",
      Some(arrow(int(), int())),
    ),
    fully_consistent_typecheck(
      "Function with labeled param",
      "fun (a=x) -> 4",
      Some(arrow(prod_entries([labeled("a", unknown(Internal))]), int())),
    ),
    fully_consistent_typecheck(
      "bifunction",
      "fun x : Int, y: Int -> x + y",
      Some(arrow(prod([int(), int()]), int())),
    ),
    fully_consistent_typecheck(
      "bifunction",
      "fun x : Int, y: Int -> x + y",
      Some(arrow(prod([int(), int()]), int())),
    ),
    fully_consistent_typecheck(
      "function application",
      "float_of_int(1)",
      Some(float()),
    ),
    fully_consistent_typecheck(
      "function deferral",
      "string_sub(\"hello\", 1, _)",
      Some(arrow(int(), string())),
    ),
    fully_consistent_typecheck(
      "Fixpoint in function position",
      {|(fix f : (Int -> Int) -> fun x -> x + 1)(3)|},
      Some(int()),
    ),
    fully_consistent_typecheck(
      "Deferrals applied to known type",
      {|string_sub(_, 2, 3)|},
      Some(arrow(string(), string())),
    ),
    fully_consistent_typecheck(
      "Deferrals applied to unknown type",
      {|?(1, _, _)|},
      Some(
        arrow(
          prod([unknown(Internal), unknown(Internal)]),
          unknown(Internal),
        ),
      ),
    ),
    test_case("Wrong number of deferrals", `Quick, () =>
      annotated_tree_test(
        {|string_sub(_, _, 2, 3)|},
        unknown(Internal),
        FIError.Exp.(
          deferred_ap(
            ~ann=
              Some(
                Marks([
                  IsBadPartialAp(
                    ArityMismatch({
                      expected: 3,
                      actual: 4,
                    }),
                  ),
                ]),
              ),
            var("string_sub"),
            [deferral(InAp), deferral(InAp), int(2), int(3)],
          )
        ),
      )
    ),
    test_case("Unknown arg could be any arity for deferrals", `Quick, () =>
      annotated_tree_test(
        {|(? : (? -> ?))(1, _, _)|},
        arrow(
          prod([unknown(Internal), unknown(Internal)]),
          unknown(Internal),
        ),
        FIError.(
          Exp.(
            deferred_ap(
              asc(
                empty_hole(),
                Typ.(
                  arrow(
                    unknown(Hole(EmptyHole)),
                    unknown(Hole(EmptyHole)),
                  )
                ),
              ),
              [int(1), deferral(InAp), deferral(InAp)],
            )
          )
        ),
      )
    ),
    test_case("Deferral outside of function args", `Quick, () =>
      annotated_tree_test(
        {|1 + _|},
        int(),
        FIError.Exp.(
          bin_op(
            Int(Plus),
            int(1),
            deferral(~ann=Some(Marks([IsDeferral(OutsideAp)])), OutsideAp),
          )
        ),
      )
    ),
  ],
);
