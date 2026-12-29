/* Whether an evaluated program is a value: a finished form, not a stuck
   result. The evaluator leaves a stuck result wrapped in a closure, at any
   depth, and a value bare or as a function in a closure. */
open Alcotest;
open Language;
open Test_Evaluator_Prelude;

let check_is_value = (expected, src) =>
  check(
    bool,
    src,
    expected,
    ValueChecker.is_value(parse_and_evaluate(src)),
  );

let rec check_finished = (env, d) =>
  ValueChecker.CV.transition(check_finished, ~mode=`Substitution, env, d);

/* A probe sample's value classification must agree before and after closing
   its environments, and must be finished (Value or Indet, never Expr): a
   closure around a stuck form must not look like a finished value, and no
   closure in a sample may hold an unevaluated redex. */
let sample_agrees_with_closed = (sample: Sample.t): bool => {
  let raw = check_finished(Environment.empty, sample.value);
  let closed =
    check_finished(
      Environment.empty,
      Substitution.in_exp(Environment.empty, sample.value),
    );
  !Poly.equal(raw, ValueChecker.Expr) && Poly.equal(raw, closed);
};

let has_closure = (exp: Exp.t): bool => {
  let found = ref(false);
  let _ =
    Exp.map_term(
      ~f_exp=
        (continue, e) => {
          switch (e.term) {
          | Closure(_) => found := true
          /* Intentionally a wildcard: only looking for any Closure node. */
          | _ => ()
          };
          continue(e);
        },
      exp,
    );
  found^;
};

let qcheck_probe_samples_value_checker = {
  let evaluated = QuickAndSlow.aim(~minimum=20, "programs with samples");
  let with_closure =
    QuickAndSlow.aim(~minimum=10, "samples holding a closure");
  let all_probes: probes = {
    all: true,
    own: [],
  };
  QuickAndSlow.law(
    ~quick=100,
    ~count=500,
    ~aims=[evaluated, with_closure],
    "Probe samples agree with ValueChecker before and after closing",
    QCheck_Util.arb_exp_full(~fuel=2, ~size=5, ()),
    exp => {
      let (info_map, elab) =
        statics_with_probes(~check_entries=false, all_probes, exp);
      let eval_info = eval_info_with_probes(all_probes, exp, info_map);
      switch (
        Evaluator.evaluate_and_limit(
          ~step_limit=2000,
          ~eval_info,
          ~env=Builtins.env_init,
          elab,
        )
      ) {
      | StepLimitExceeded => true
      | LimitedCompleted((_, state)) =>
        let samples =
          Sample.Map.fold(
            (_, ss, acc) => List.rev_append(ss, acc),
            EvaluatorState.get_probes(state),
            [],
          );
        if (!List.is_empty(samples)) {
          QuickAndSlow.reach(evaluated);
        };
        List.for_all(
          samples,
          ~f=(s: Sample.t) => {
            if (has_closure(s.value)) {
              QuickAndSlow.reach(with_closure);
            };
            sample_agrees_with_closed(s);
          },
        );
      };
    },
  );
};

let tests = (
  "ValueChecker",
  [
    test_case("A finished form is a value", `Quick, () =>
      List.iter(
        [
          "1",
          "fun x -> x",
          "typfun a -> 1",
          "let f = fun x -> f(x) in f",
          "let x = fun y -> x in x",
          "[fun x -> x, fun y -> y]",
          "(1, [2])",
        ],
        ~f=check_is_value(true),
      )
    ),
    test_case("A stuck result is not a value", `Quick, () =>
      List.iter(
        [
          "if ? then 1 else 2",
          "let y = 1 in if ? then y else 2",
          "[if ? then 1 else 2]",
          "(1, (if ? then 1 else 2))",
          "[[if ? then 1 else 2]]",
          "(1, case ? | 1 => 2 end)",
        ],
        ~f=check_is_value(false),
      )
    ),
    ...qcheck_probe_samples_value_checker,
  ],
);
