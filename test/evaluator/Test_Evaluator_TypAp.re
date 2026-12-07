open Alcotest;
open Test_Evaluator_Prelude;

/* The program stepped to a value by substitution, as the stepper runs it. */
let steps_to = (expected: string, program: string) =>
  switch (full_small_step_reduction(elaborate(parse_exp(program)))) {
  | LimitedCompleted((result, _)) =>
    check(dhexp_typ, program, parse_exp(expected), result)
  | StepLimitExceeded => fail("step limit exceeded: " ++ program)
  };

/* Printed with function bodies and ascriptions shown. */
let printed_with_ascriptions = (exp: Language.Exp.t): string =>
  Haz3lcore.ExpToSegment.(
    exp_to_segment(
      ~settings={
        ...
          Settings.of_core(
            ~inline=true,
            ~fold_fn_bodies=`NoFold,
            Language.CoreSettings.off,
          ),
        show_ascriptions: true,
      },
      exp,
    )
  )
  |> EditingPrelude.print_seg;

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
    /* Both aliases are bound outside the result, so each prints as written.
       Printed apart by number, the second `T`, Bool, was `T1`: the name of
       the String alias. That the two print alike is
       https://github.com/hazelgrove/hazel/issues/2971 */
    test_case(
      "a result prints a type bound outside it as written, not as another name the program binds",
      `Quick,
      () => {
        let printed =
          printed_with_ascriptions(
            parse_and_evaluate(
              {|type T1 = String in
type T = Int in
let f = fun (x : T) -> x in
type T = Bool in
let g = fun (y : T) -> y in
(f, g)|},
            ),
          );
        check(
          bool,
          printed,
          false,
          String.is_substring(printed, ~substring="T1"),
        );
      },
    ),
    /* Elaboration makes a type name nothing binds the unknown type
       (Typ.normalize, through Ctx.lookup_alias), so no elaborated term
       holds the name for a type function variable to capture. Captured,
       each `1` below would be cast to Bool. */
    test_case(
      "an unbound type argument is not captured by a type function variable of its name",
      `Quick,
      () =>
      parse_and_evaluate_test(
        "1",
        {|(typfun A -> typfun T -> fun y -> (y : A))@<T>@<Bool>(1)|},
      )
    ),
    test_case(
      "an unbound name in an ascription is not captured by a type function its function is substituted into",
      `Quick,
      () =>
      steps_to("1", {|let f = fun y -> (y : T) in (typfun T -> f(1))@<Bool>|})
    ),
    test_case(
      "an unbound name in a pattern annotation is not captured by a type function its function is substituted into",
      `Quick,
      () =>
      steps_to("1", {|let f = fun (y : T) -> y in (typfun T -> f(1))@<Bool>|})
    ),
  ],
);
