open Alcotest;
open Haz3lcore;
open Language;
open Test_Evaluator_Prelude;
open IdTagged.FreshGrammar;
open Exp;

let settings = ExpToSegment.Settings.of_core(~inline=true, CoreSettings.on);
let exp_to_segment = ExpToSegment.exp_to_segment(~settings);
/* A model, as written */
let written_to_segment = ExpToSegment.Syntax.exp_to_segment(~settings);
let tests = (
  "Evaluator.Livelit",
  [
    test_case("Ensure evaluation of livelit is as expected", `Quick, () => {
      List.iter(
        ~f=
          (livelit: LivelitCtx.raw_livelit) => {
            let model = livelit.model_default;
            let expected_eval =
              switch (LivelitName.to_string(livelit.name)) {
              | "slider" => sint(50)
              | "emotion" => string("neutral")
              | "js" => string("")
              | name => Alcotest.fail("Unknown Livelit " ++ name)
              };

            let model_string =
              switch (model) {
              | {term: Tuple(_), _} =>
                Printer.of_segment(written_to_segment(model))
              | _ =>
                "(" ++ Printer.of_segment(written_to_segment(model)) ++ ")"
              };

            parse_and_evaluate_test(
              Printer.of_segment(exp_to_segment(expected_eval)),
              "^" ++ LivelitName.to_string(livelit.name) ++ model_string,
            );
          },
        Livelit.livelits,
      )
    }),
  ],
);
