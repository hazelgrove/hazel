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
    /* The closure's `T` is the alias; the binder, renamed apart from it by
       statics, must not print as `T` too. */
    test_case(
      "a result prints a renamed binder apart from the name it shadows",
      `Quick,
      () =>
      check(
        string,
        "printed",
        Haz3lcore.ExpToSegment.(
          exp_to_segment(
            ~settings=
              Settings.of_core(~inline=true, Language.CoreSettings.off),
            parse_exp({|typfun T1 -> (fun (x : Int) : T -> x, (? : T1))|}),
          )
        )
        |> EditingPrelude.print_seg,
        Haz3lcore.ExpToSegment.(
          exp_to_segment(
            ~settings=
              Settings.of_core(~inline=true, Language.CoreSettings.off),
            parse_and_evaluate(
              {|type T = Int in let f = fun (x : T) -> x in typfun T -> (f, (? : T))|},
            ),
          )
        )
        |> EditingPrelude.print_seg,
      )
    ),
  ],
);
