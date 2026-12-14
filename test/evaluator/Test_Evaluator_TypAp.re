open Alcotest;
open Test_Evaluator_Prelude;

/* The program stepped to a value by substitution, as the stepper runs it. */
let steps_to = (expected: string, program: string) =>
  switch (full_small_step_reduction(elaborate(parse_exp(program)))) {
  | LimitedCompleted((result, _)) =>
    check(dhexp_typ, program, parse_exp(expected), result)
  | StepLimitExceeded => fail("step limit exceeded: " ++ program)
  };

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
    /* The binder is another variable than the alias, though written alike. */
    test_case(
      "typfun binder shadows a type alias, so the body keeps `y` (#1717)",
      `Quick,
      () =>
      evaluation_test(
        "type y = Int in typfun y -> (? : y)",
        Language.IdTagged.FreshGrammar.(
          Exp.typ_fun(
            TPat.var("y"),
            Exp.asc(Exp.empty_hole(), Typ.var("y")),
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
    /* The closure's `T` was the alias, which elaboration replaces by its
       definition, so the closure mentions `Int` and the binder named `T`
       prints as written rather than renamed apart from it. */
    test_case(
      "a result's closure over an alias names its definition, not the alias",
      `Quick,
      () =>
      check(
        string,
        "printed",
        "typfun T -> (fun (x:((Int))):(Int) -> x, (?:T))",
        printed_with_ascriptions(
          parse_and_evaluate(
            {|type T = Int in let f = fun (x : T) -> x in typfun T -> (f, (? : T))|},
          ),
        ),
      )
    ),
    /* Both aliases are bound outside the result, which names each by its
       definition: printed by name, both would read `T` (#2971), and printed
       apart by number, the second `T`, Bool, was `T1`, the name of the
       String alias. */
    test_case(
      "a result names each alias bound outside it by its definition",
      `Quick,
      () =>
      check(
        string,
        "printed",
        "(fun (x:((Int))):(Int) -> x, fun (y:((Bool))):(Bool) -> y)",
        printed_with_ascriptions(
          parse_and_evaluate(
            {|type T1 = String in
type T = Int in
let f = fun (x : T) -> x in
type T = Bool in
let g = fun (y : T) -> y in
(f, g)|},
          ),
        ),
      )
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
    /* A typfun's environment can't mention its binder, so type application
       must not walk it: when it did, each len@<A> rewrote both 200-element
       lists, and this took tens of seconds (2493/F26). */
    test_case(
      "type application doesn't rewrite the typfun's environment",
      `Quick,
      () => {
        let program = {|
let mk : Int -> [Int] = fun k -> if k == 0 then [] else k :: mk(k - 1) in
let xs = mk(200) in
let ys = mk(200) in
let len : forall A -> [A] -> Int =
  typfun A -> fun l -> case l | [] => 0 | hd :: t => 1 + len@<A>(t) end in
let f = fun (u : Int) -> len@<Int>(xs) + len@<Int>(ys) + u in
f(1) + f(2) + f(3) + f(4)|};
        let elaborated = elaborate(parse_exp(program));
        let t0 = Stdlib.Sys.time();
        let result = evaluate(elaborated);
        let ms = (Stdlib.Sys.time() -. t0) *. 1000.;
        check(dhexp_typ, "result", parse_exp("1610"), result);
        check(
          bool,
          Printf.sprintf("under 3s (took %.0fms)", ms),
          true,
          Float.(ms < 3000.),
        );
      },
    ),
  ],
);
