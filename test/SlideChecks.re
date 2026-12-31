open Language;
open Alcotest;

/* Each written test in a worked example must actually run. */
let sites = term => {
  let tests = ref([]);
  let visit = (cont, e: Exp.t) => {
    switch (e.term) {
    | Test(_)
    | HintedTest(_) => tests := [e, ...tests^]
    /* Only these two surface forms denote written test assertions.
       Every other node is still traversed for assertions inside it. */
    | _ => ()
    };
    cont(e);
  };
  ignore(Exp.map_term(~f_exp=visit, term));
  tests^;
};

let run = (~name, term, elaborated) => {
  let tests = sites(term);
  let results =
    switch (
      Evaluator.evaluate_and_limit(
        ~step_limit=1000000,
        ~env=Builtins.env_init,
        elaborated,
      )
    ) {
    | StepLimitExceeded => fail(name ++ " ran out of steps")
    | LimitedCompleted((_, state)) =>
      TestResults.mk_results(EvaluatorState.get_tests(state))
    };
  let ids = xs =>
    List.map(xs, ~f=Id.to_string) |> List.sort(~compare=String.compare);
  check(
    list(string),
    name ++ " runs exactly the written tests",
    ids(List.map(tests, ~f=IdTagged.rep_id)),
    ids(List.map(results.test_map, ~f=fst)),
  );
  results;
};

let programs = folder => {
  let dir = "hazel-programs/" ++ folder;
  List.find_exn([dir, "../" ++ dir], ~f=Stdlib.Sys.file_exists);
};
