open Alcotest;
open Haz3lcore;
open Language;
open Test_Evaluator_Prelude;
open IdTagged.FreshGrammar;
open Exp;

let exp_to_segment =
  ExpToSegment.(
    exp_to_segment(
      ~ctx=in_scope_everywhere,
      ~settings=Settings.of_core(~inline=true, CoreSettings.on),
    )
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

/* A probe is on the livelit's id, so the expansion must be evaluated there. */
let probed = () => {
  let exp = parse_exp("let l = ^slider(12) in l + 1");
  let own = ref([]);
  let f_exp = (continue, e: Language.Exp.t) => {
    if (Poly.equal(Language.Exp.cls_of_term(e.term), LivelitAp)) {
      own := [Language.Exp.rep_id(e), ...own^];
    };
    continue(e);
  };
  ignore(Language.Exp.map_term(~f_exp, exp));
  let probes: probes = {
    all: false,
    own: own^,
  };
  let (map, elab) = statics_with_probes(probes, exp);
  let (_, state) =
    Evaluator.evaluate(
      ~eval_info=eval_info_with_probes(probes, exp, map),
      ~env=Builtins.env_init,
      elab,
    );
  let probes = EvaluatorState.get_probes(state);
  let values =
    List.concat_map(own^, ~f=id =>
      Sample.Map.lookup(id, probes)
      |> Option.value(~default=[])
    )
    |> List.map(~f=(sample: Sample.t) => sample.value);
  check(list(dhexp_typ), "the probe's values", [parse_exp("12")], values);
};

/* Moving a livelit's model invalidates its cached result and matches fresh
   evaluation; editing elsewhere reuses what depends on it. */
let edited_slider_model = () => {
  let exp = parse_exp("let l = ^slider(12) in let r = l + 1 in (r, 777)");
  let (_, _, prev) = Test_Evaluator_Incremental.eval_incr(exp);
  let moved =
    Test_Evaluator_Incremental.replace_int_lit(~from=12, ~to_=13, exp);
  Test_Evaluator_Properties.check_incremental_against_fresh(
    ~msg="moving a slider updates the result",
    ~require_comparison=true,
    exp,
    moved,
  );
  let elsewhere =
    Test_Evaluator_Incremental.replace_int_lit(~from=777, ~to_=778, exp);
  let (result, _, incr) =
    Test_Evaluator_Incremental.eval_incr(~prev, elsewhere);
  check(dhexp_typ, "edit elsewhere", parse_exp("(13, 778)"), result);
  let r_rhs = Test_Evaluator_Incremental.nth_top_level_rhs(1, elsewhere);
  check(
    Alcotest.bool,
    "binding depending on the slider is reused",
    true,
    Test_Evaluator_Incremental.directly_reused(
      Language.Exp.rep_id(r_rhs),
      incr,
    ),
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
    test_case(
      "Moving a slider vs editing elsewhere",
      `Quick,
      edited_slider_model,
    ),
    test_case("A probe on a livelit shows its value", `Quick, probed),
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
