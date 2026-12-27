open Alcotest;
open Haz3lcore;
open Language;
open Test_Evaluator_Prelude;
open IdTagged.FreshGrammar;
open Exp;

let exp_to_segment =
  ExpToSegment.(
    exp_to_segment(~settings=Settings.of_core(~inline=true, CoreSettings.on))
  );
/* Hazel currently supplies livelits through Ctx. Give ^slider an expansion
   that reads its model as an expression, then change the definition alone.
   The variable slider matters here because the model actually reads it. */
let changed_expansion = () => {
  let ctx = Builtins.ctx_init(Some(Int));
  let slider = Ctx.lookup_livelit(ctx, "slider") |> Option.value_exn;
  let definition = expand =>
    Ctx.extend(
      ctx,
      LivelitEntry({
        ...slider,
        id: Id.mk(),
        expand,
      }),
    );
  let run = (~prev=IncrEval.empty, ctx, exp) => {
    let (map, elab) = Statics.mk(CoreSettings.on, ctx, exp);
    Evaluator.evaluate(
      ~prev,
      ~eval_info=StandaloneProgram.eval_info(map),
      ~env=Builtins.env_init,
      elab,
    );
  };
  let exp = parse_exp("let slider = 2 in let l = ^slider(slider) in l + 1");
  let model =
    definition((e: Language.Exp.t) => Some(Language.Exp.fresh(e.term)));
  let (_, before) = run(model, exp);
  let edited =
    Test_Evaluator_Incremental.replace_int_lit(~from=2, ~to_=5, exp);
  let (result, after) = run(~prev=before.incr_eval, model, edited);
  check(
    dhexp_typ,
    "the model reads the new binding",
    parse_exp("6"),
    result,
  );
  let constant = definition(_ => Some(parse_exp("9")));
  let (result, _) = run(~prev=after.incr_eval, constant, edited);
  check(
    dhexp_typ,
    "the new expansion takes effect",
    parse_exp("10"),
    result,
  );
};

let tests = (
  "Evaluator.Livelit",
  [
    test_case(
      "Edits to a model dependency and definition",
      `Quick,
      changed_expansion,
    ),
    test_case("Ensure evaluation of livelit is as expected", `Quick, () => {
      List.iter(
        ~f=
          (livelit: LivelitCtx.raw_livelit) => {
            let model = livelit.model_default;
            let expected_eval =
              switch (livelit.name) {
              | "slider" => sint(50)
              | "emotion" => string("neutral")
              | "js" => string("")
              | _ => Alcotest.fail("Unknown Livelit " ++ livelit.name)
              };

            let model_string =
              switch (model) {
              | { term: Tuple(_), _ } =>
                Printer.of_segment(exp_to_segment(model))
              | _ => "(" ++ Printer.of_segment(exp_to_segment(model)) ++ ")"
              };

            parse_and_evaluate_test(
              Printer.of_segment(exp_to_segment(expected_eval)),
              "^" ++ livelit.name ++ model_string,
            );
          },
        Livelit.livelits,
      )
    }),
    test_case("emotion of a number past the machine integers", `Quick, () =>
      parse_and_evaluate_test({|"happy"|}, "^emotion(12345678901)")
    ),
    test_case(
      "livelits of a negative number",
      `Quick,
      () => {
        parse_and_evaluate_test({|"sad"|}, "^emotion(-5)");
        parse_and_evaluate_test({|"sad"|}, "^emotion(-12345678901)");
        parse_and_evaluate_test("0", "^slider(-5) + 5");
      },
    ),
  ],
);
