open Alcotest;
open Test_Evaluator_Prelude;

let tests = (
  "Evaluator.TypAp",
  [
    test_case("Explicit polymorphism with type alias", `Quick, () =>
      parse_and_evaluate_test(
        "[5, 3]",
        {|type T=String in
let map = typfun a ->typfun b -> fun f :(a ->b), as : [a] -> let bs : [b] =
  case as
    | [] => []
    | (a :: as) => f(a) :: map@<a>@<b>(f, as)
  end
in bs in

map@<T>@<Int>(fun e -> string_length(e), ["hello","bar"])|},
      )
    ),
    /* Test_Statics_Polymorphism pins the type this result has to agree with. */
    /* The binder is numbered by statics since `y` is in scope (Typ.unshadow). */
    test_case(
      "typfun binder shadows a type alias, so the body keeps `y` (#1717)",
      `Quick,
      () =>
      evaluation_test(
        "type y = Int in typfun y -> (? : y)",
        Language.IdTagged.FreshGrammar.(
          Exp.typ_fun(
            Language.TPat.rename(TyVar_Util.renamed("y", 1), TPat.var("y")),
            Exp.asc(
              Exp.empty_hole(),
              Language.Typ.temp(Var(TyVar_Util.renamed("y", 1))),
            ),
            None,
          )
        ),
        elaborate(parse_exp({|type y = Int in typfun y -> (? : y)|})),
      )
    ),
    /* Test_Statics_Modules pins the annotation this reads as `Int -> Int`. */
    test_case(
      "A poly binder named like an outer alias does not capture a path in its body",
      `Quick,
      () =>
      parse_and_evaluate_test(
        "4",
        {|type T = Int in
module y = { type U = T } in
let f : poly T -> (y.U) -> Int = typfun T -> fun x -> x + 1 in
f@<Bool>(3)|},
      )
    ),
    /* Built by hand: the parser does not put an annotation inside a broken
       pattern. */
    test_case(
      "A broken binder's written annotation does not reach a type application",
      `Quick,
      () => {
        open Language.IdTagged.FreshGrammar;
        let annotated =
          Pat.asc(
            Pat.var("x"),
            Typ.sig_([Sig.sig_let(Pat.asc(Pat.var("y"), Typ.var("T")))]),
          );
        let body =
          Exp.let_(
            Pat.multi_hole([Language.Grammar.Pat(annotated)]),
            Exp.int(2),
            Exp.int(1),
          );
        evaluation_test(
          "the broken binder matches anything",
          parse_exp("1"),
          elaborate(
            Exp.typ_ap(Exp.typ_fun(TPat.var("T"), body, None), Typ.int()),
          ),
        );
      },
    ),
  ],
);
