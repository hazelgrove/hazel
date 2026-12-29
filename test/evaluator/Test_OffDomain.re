open Language;
/* Throwaway: which shipped programs reach an undefined operation? */
let tests = (
  "Evaluator.OffDomain",
  [
    Alcotest.test_case("corpus", `Quick, () => {
      let found = ref([]);
      let n = ref(0);
      let look = (name, exp) => {
        let (info, elab) = StandaloneProgram.statics_and_elab(exp);
        let eval_info =
          Test_Evaluator_Prelude.eval_info_with_probes(
            {all: true, own: []},
            exp,
            info,
          );
        switch (
          Evaluator.evaluate_and_limit(
            ~prev=IncrEval.empty,
            ~eval_info,
            ~env=Builtins.env_init,
            ~step_limit=300000,
            elab,
          )
        ) {
        | StepLimitExceeded => found := [name ++ " LIMIT", ...found^]
        | LimitedCompleted((v, state)) =>
          incr(n);
          let holes = e =>
            Final.error_holes(e)
            |> List.map(~f=((op, _)) =>
                 name ++ " HOLE " ++ Test_Statics_ElabTypes.text(op)
               );
          let samples =
            EvaluatorState.get_probes(state)
            |> Id.Map.data
            |> List.concat
            |> List.concat_map(~f=(s: Sample.t) =>
                 List.map(holes(s.value), ~f=h => "inside " ++ h)
               );
          let reported =
            Id.Map.to_alist(EvaluatorState.get_errors(state))
            |> List.map(~f=((id, _)) =>
                 "LISTED "
                 ++ name
                 ++ " "
                 ++ Option.value_map(
                      Statics.Map.lookup_exp(id, info), ~default="?", ~f=i =>
                      Test_Statics_ElabTypes.text(i.user_term)
                    )
               );
          found := reported @ found^;
          found :=
            holes(v)
            @ List.dedup_and_sort(samples, ~compare=String.compare)
            @ found^;
        | exception e =>
          found := [name ++ " RAISES " ++ Exn.to_string(e), ...found^]
        };
      };
      ["hazel-programs", "../hazel-programs"]
      |> List.concat_map(~f=ParsedCorpus.find_hz)
      |> List.dedup_and_sort(~compare=String.compare)
      |> List.iter(~f=path => {
           let src = ParsedCorpus.normalize(In_channel.read_all(path));
           switch (
             Option.first_some(
               Haz3lcore.FastParse.of_text(~root=Exp, src),
               ParsedCorpus.to_segment(~root=Exp, src),
             )
           ) {
           | None => found := [path ++ " NOPARSE", ...found^]
           | Some(seg) => look(path, Haz3lcore.MakeTerm.go(seg).term)
           };
         });
      List.iter(Web.TutorialSettings.lessons, ~f=(l: Web.TutorialText.lesson) => {
        let spec = Lazy.force(l.spec);
        let go = (what, spec) => {
          let editors =
            Web.Tutorial.map(
              spec,
              Haz3lcore.Editor.Model.mk(~root=Exp),
              Haz3lcore.Editor.Model.mk(~root=Exp),
            );
          look(
            l.title ++ what,
            Web.Tutorial.stitch_term(editors).hidden_tests.term,
          );
        };
        go(" (as it starts)", spec);
        switch (spec.solution) {
        | Some(your_impl) => go(" (solution)", {...spec, your_impl})
        | None => ()
        };
      });
      Alcotest.failf(
        "AssertionError CORPUS %d programs\n%s",
        n^,
        String.concat(~sep="\n", found^),
      );
    }),
  ],
);
