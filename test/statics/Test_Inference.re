open Alcotest;
open Language;

module F = IdTagged.FreshGrammar;

let typ = testable(Fmt.using(Typ.show, Fmt.string), Typ.fast_equal);

let choices = (hole: Typ.t, solutions) => {
  switch (hole.term) {
  | Unknown(p) =>
    Inference.SolutionMap.lookup_prov(p, solutions)
    |> Option.map(~f=Inference.Solution.all_types_from_solution)
    |> Option.value(~default=[])
    |> List.sort(~compare=(a, b) =>
         String.compare(Typ.pretty_print(a), Typ.pretty_print(b))
       )
  | _ => fail("Expected a type hole")
  };
};

let infer = exp => {
  let (m, _) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), exp);
  Inference.of_info_map(m);
};

let check_inferred = (label, expected, hole, exp) =>
  check(list(typ), label, expected, choices(hole, infer(exp)));

let tests = (
  "Inference",
  [
    test_case(
      "Converging list constraints expand to one distinct type",
      `Quick,
      () => {
        let hole = F.Typ.empty_hole();
        let element = F.Typ.empty_hole();
        let solutions =
          Inference.go([
            Con(hole, F.Typ.list(element)),
            Con(hole, F.Typ.list(F.Typ.int())),
            Con(element, F.Typ.int()),
          ]);
        let prov =
          switch (hole.term) {
          | Unknown(p) => p
          | _ => fail("Expected hole")
          };
        let solution =
          Inference.SolutionMap.lookup_prov(prov, solutions)
          |> Option.value_exn;
        check(
          list(typ),
          "unique expanded type",
          [F.Typ.list(F.Typ.int())],
          Inference.Solution.all_types_from_solution(solution),
        );
        check(
          bool,
          "not multiple after convergence",
          false,
          Inference.Solution.has_multiple_types(solution),
        );
      },
    ),
    test_case(
      "An ascribed type hole infers a primitive",
      `Quick,
      () => {
        let hole = F.Typ.empty_hole();
        check_inferred(
          "Int",
          [F.Typ.int()],
          hole,
          F.Exp.asc(F.Exp.int(42), hole),
        );
      },
    ),
    test_case(
      "Inference retains list and tuple structure",
      `Quick,
      () => {
        let hole = F.Typ.empty_hole();
        let exp =
          F.Exp.asc(
            F.Exp.list_lit([
              F.Exp.tuple([F.Exp.int(1), F.Exp.bool(true)]),
            ]),
            hole,
          );
        check_inferred(
          "[(Int, Bool)]",
          [F.Typ.list(F.Typ.prod([F.Typ.int(), F.Typ.bool()]))],
          hole,
          exp,
        );
      },
    ),
    test_case(
      "An argument type hole receives demands from its body",
      `Quick,
      () => {
        let hole = F.Typ.empty_hole();
        let exp =
          F.Exp.fn(
            F.Pat.asc(F.Pat.var("x"), hole),
            F.Exp.bin_op(Int(Plus), F.Exp.var("x"), F.Exp.int(1)),
            None,
            None,
          );
        check_inferred("argument Int", [F.Typ.int()], hole, exp);
      },
    ),
    test_case(
      "A function type hole retains both arrow components",
      `Quick,
      () => {
        let hole = F.Typ.empty_hole();
        let exp =
          F.Exp.asc(
            F.Exp.fn(
              F.Pat.asc(F.Pat.var("x"), F.Typ.int()),
              F.Exp.bool(true),
              None,
              None,
            ),
            hole,
          );
        check_inferred(
          "Int -> Bool",
          [F.Typ.arrow(F.Typ.int(), F.Typ.bool())],
          hole,
          exp,
        );
      },
    ),
    test_case(
      "A hole keeps conflicting candidates from separate uses",
      `Quick,
      () => {
        let hole = F.Typ.empty_hole();
        let exp =
          F.Exp.let_(
            F.Pat.asc(F.Pat.var("x"), hole),
            F.Exp.empty_hole(),
            F.Exp.tuple([
              F.Exp.asc(F.Exp.var("x"), F.Typ.bool()),
              F.Exp.asc(F.Exp.var("x"), F.Typ.int()),
            ]),
          );
        check_inferred(
          "Bool or Int",
          [F.Typ.bool(), F.Typ.int()],
          hole,
          exp,
        );
      },
    ),
    test_case(
      "Solutions refresh after editing around the same hole",
      `Quick,
      () => {
        let hole = F.Typ.empty_hole();
        check_inferred(
          "before",
          [F.Typ.int()],
          hole,
          F.Exp.asc(F.Exp.int(1), hole),
        );
        check_inferred(
          "after",
          [F.Typ.bool()],
          hole,
          F.Exp.asc(F.Exp.bool(true), hole),
        );
      },
    ),
    test_case(
      "Application constrains an unknown function's input and output",
      `Quick,
      () => {
        let hole = F.Typ.empty_hole();
        let exp =
          F.Exp.let_(
            F.Pat.asc(F.Pat.var("f"), hole),
            F.Exp.empty_hole(),
            F.Exp.asc(
              F.Exp.ap(Forward, F.Exp.var("f"), F.Exp.int(1)),
              F.Typ.bool(),
            ),
          );
        check_inferred(
          "Int -> Bool",
          [F.Typ.arrow(F.Typ.int(), F.Typ.bool())],
          hole,
          exp,
        );
      },
    ),
    test_case(
      "Conditional branches constrain a type hole",
      `Quick,
      () => {
        let hole = F.Typ.empty_hole();
        let exp =
          F.Exp.if_(
            F.Exp.bool(true),
            F.Exp.asc(F.Exp.empty_hole(), hole),
            F.Exp.int(1),
          );
        check_inferred("branch Int", [F.Typ.int()], hole, exp);
      },
    ),
    test_case(
      "Match patterns constrain the scrutinee's type hole",
      `Quick,
      () => {
        let hole = F.Typ.empty_hole();
        let exp =
          F.Exp.match(
            F.Exp.asc(F.Exp.empty_hole(), hole),
            [
              (F.Pat.int(1), F.Exp.bool(true)),
              (F.Pat.wild(), F.Exp.bool(false)),
            ],
          );
        check_inferred("scrutinee Int", [F.Typ.int()], hole, exp);
      },
    ),
    test_case(
      "Type inference preserves a missing binder",
      `Quick,
      () => {
        let hole = F.Typ.empty_hole();
        let body = F.Typ.empty_hole();
        let binder = F.TPat.empty_hole();
        let poly = F.Typ.poly(binder, body);
        let solutions =
          Inference.go([
            Con(hole, poly),
            Con(poly, F.Typ.poly(F.TPat.var("a"), F.Typ.int())),
          ]);
        switch (choices(hole, solutions)) {
        | [{term: Poly(actual_binder, actual_body), _}] =>
          check(
            testable(Fmt.using(TPat.show, Fmt.string), TPat.equal),
            "binder remains unwritten",
            binder,
            actual_binder,
          );
          check(typ, "body still inferred", F.Typ.int(), actual_body);
        | _ => fail("Expected one polymorphic type")
        };
      },
    ),
    test_case(
      "Type inference preserves a written binder",
      `Quick,
      () => {
        let hole = F.Typ.empty_hole();
        let body = F.Typ.empty_hole();
        let binder = F.TPat.var("a");
        let solutions =
          Inference.go([
            Con(hole, F.Typ.poly(binder, body)),
            Con(body, F.Typ.var("a")),
          ]);
        check(
          list(typ),
          "written binder and body",
          [F.Typ.poly(binder, F.Typ.var("a"))],
          choices(hole, solutions),
        );
      },
    ),
    test_case(
      "Solver retains cyclic-hole handling",
      `Quick,
      () => {
        let hole = F.Typ.empty_hole();
        let solutions =
          Inference.go([Con(hole, F.Typ.arrow(hole, F.Typ.int()))]);
        check(
          list(typ),
          "recursive arrow",
          [F.Typ.arrow(F.Typ.empty_hole(), F.Typ.int())],
          choices(hole, solutions),
        );
      },
    ),
  ],
);
