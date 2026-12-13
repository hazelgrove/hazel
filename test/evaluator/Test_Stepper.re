open Alcotest;
open Language;
open Test_Evaluator_Prelude;

let tests = (
  "Evaluator.Stepper",
  [
    test_case(
      "Failed tests produce bounded predicate probe samples",
      `Quick,
      () => {
        let calls =
          List.init(25, ~f=i => Printf.sprintf("check(%d); ", i + 1))
          |> String.concat(~sep="");
        let (info_map, program) =
          Statics.mk(
            CoreSettings.on,
            Builtins.ctx_init(Some(Int)),
            parse_exp(
              "let unused = 99 in let f = fun x -> x + 1 in "
              ++ "let check = fun x -> test f(x) == 1 end in "
              ++ calls
              ++ {|check(0); hint "Other" test false end; test true end; ()|},
            ),
          );
        let eval_info =
          EvalInfo.of_info_map(
            ~probe_all=false,
            ~targets=Sample.no_targets,
            info_map,
          );
        let (_, state) =
          Evaluator.evaluate(~env=Builtins.env_init, ~eval_info, program);
        let probes = EvaluatorState.get_probes(state);
        let all_samples =
          Util.Id.Map.to_alist(probes) |> List.concat_map(~f=snd);
        let predicate_samples =
          List.filter(all_samples, ~f=(sample: Sample.t) =>
            List.exists(sample.env, ~f=(entry: Sample.Env.entry) =>
              String.equal(entry.binding.name, "x")
            )
          );
        let values = samples =>
          List.map(samples, ~f=(sample: Sample.t) =>
            List.find_map(sample.env, ~f=(entry: Sample.Env.entry) =>
              switch (entry.value) {
              | Val(value) when String.equal(entry.binding.name, "x") =>
                Some(value)
              | _ => None
              }
            )
          );
        let expected =
          List.init(10, ~f=i => i + 1)
          @ [25]
          |> List.map(~f=n => Some(IdTagged.FreshGrammar.Exp.int(n)));
        switch (predicate_samples) {
        | [latest, ..._] =>
          check(
            list(option(dhexp_typ)),
            "first ten and latest contain their own bindings",
            expected,
            values(List.rev(predicate_samples)),
          );
          check(
            bool,
            "capture only the predicate's bindings, with functions retained",
            true,
            List.for_all(predicate_samples, ~f=(sample: Sample.t) =>
              List.length(sample.env) == 2
              && List.exists(sample.env, ~f=(entry: Sample.Env.entry) =>
                   String.equal(entry.binding.name, "f")
                   && (
                     switch (entry.value) {
                     | Val(_) => true
                     | Opaque => false
                     }
                   )
                 )
            ),
          );
          check(
            int,
            "one additional sample for the hinted failure, none for the passes",
            12,
            List.length(all_samples),
          );
          check(
            bool,
            "all samples record false with a failed test origin",
            true,
            List.for_all(all_samples, ~f=(sample: Sample.t) =>
              Sample.equal_origin(sample.origin, FailedTest)
              && (
                switch (sample.value.term) {
                | Atom(Bool(false)) => true
                | _ => false
                }
              )
            ),
          );
          let segment = samples => {
            ...EvaluatorState.empty,
            probes:
              Util.Id.Map.set(
                Sample.Map.empty,
                ~key=latest.syntax_id,
                ~data=samples,
              ),
          };
          let base = segment(List.tl_exn(predicate_samples));
          let ext = segment(List.init(11, ~f=_ => latest));
          let merged =
            EvaluatorState.append(base, ext) |> EvaluatorState.get_probes;
          let retained =
            Option.value_exn(Sample.Map.lookup(latest.syntax_id, merged));
          check(
            list(option(dhexp_typ)),
            "append keeps early samples from the base and latest from the extension",
            expected,
            values(retained),
          );
        | [] => fail("Expected probe samples without a manual probe")
        };
      },
    ),
    test_case(
      "Simple arithmetic",
      `Quick,
      () => {
        open IdTagged.FreshGrammar.Exp;
        let result =
          full_small_step_reduction(
            bin_op(Float(Plus), float(1.), float(2.)),
          );

        Alcotest.check(
          step_limited,
          "1. +. 2. = 3.",
          LimitedCompleted((float(3.), EvaluatorState.empty)),
          result,
        );
      },
    ),
    test_case(
      "Simple arithmetic with unboxing",
      `Quick,
      () => {
        open IdTagged.FreshGrammar;
        open Exp;
        let result =
          full_small_step_reduction(
            ap(
              Forward,
              fn(
                Pat.var("x"),
                bin_op(Int(Plus), var("x"), int(1)),
                None,
                None,
              ),
              int(5),
            ),
          );

        Alcotest.check(
          step_limited,
          "(fun x -> x + 1)(5)",
          LimitedCompleted((int(6), EvaluatorState.empty)),
          result,
        );
      },
    ),
    test_case("Single step ascription of list", `Quick, () => {
      check(
        option(dhexp_typ),
        "let x  =[1,2,3,4] : [Int] in x -> let x = [1 : Int, 2 : Int, 3 : Int, 4 : Int] in x",
        Some(
          parse_exp({|let x = [1 : Int, 2 : Int, 3 : Int, 4 : Int] in x|}),
        ),
        single_step(
          elaborate(parse_exp({|let x  =[1,2,3,4] : [Int] in x|})),
        ),
      )
    }),
  ],
);
