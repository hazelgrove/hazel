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
let tests = (
  "Evaluator.Livelit",
  [
    test_case("Ensure evaluation of livelit is as expected", `Quick, () => {
      List.iter(
        ~f=
          (livelit: LivelitCtx.raw_livelit) => {
            let model =
              switch (livelit.impl) {
              | LivelitCtx.Builtin({ model_default, _ }) => model_default
              | Defined(_) =>
                Alcotest.fail(
                  "Livelit.livelits are built in: " ++ livelit.name,
                )
              };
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
