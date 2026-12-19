open Alcotest;
open Language;
open Test_Evaluator_Prelude;

/* A sample has finished evaluating, even when it is stuck. */
let sample_is_final = (raw: ValueChecker.t) =>
  switch (raw) {
  | Value
  | Indet => true
  | Expr =>
    QCheck.Test.fail_report("A probe captured an unfinished expression")
  };

/* Replacing captured names by their values preserves the sample's classification. */
let closing_preserves_classification = (raw, closed) =>
  Poly.equal(raw, ValueChecker.classify(closed))
  || QCheck.Test.fail_reportf(
       "Closing changed the classification of %s",
       QCheck_Util.show_core_exp(closed),
     );

let check_sample = (s: Sample.t) => {
  /* A stuck module suffix may already have its bindings substituted by
     with_items_in_front. Classify the form, as the probe does. */
  let raw = ValueChecker.classify(s.value);
  sample_is_final(raw)
  && closing_preserves_classification(
       raw,
       Substitution.in_exp(Environment.empty, s.value),
     );
};

let has_closure =
  Programs.has(
    fun
    | Closure(_) => true
    /* Only an explicit closure carries the scope we want to exercise. */
    | _ => false,
  );

let probe_all = exp => {
  let probes: probes = {
    all: true,
    own: [],
  };
  let (info, elab) = statics_with_probes(~check_entries=false, probes, exp);
  let eval_info = eval_info_with_probes(probes, exp, info);
  Evaluator.evaluate_and_limit(
    ~step_limit=2000,
    ~eval_info,
    ~env=Builtins.env_init,
    elab,
  );
};

let check_probes = (checked, closures, limited, exp) =>
  switch (probe_all(exp)) {
  /* Arbitrary terms can diverge. The evaluator returns no state at the limit. */
  | StepLimitExceeded =>
    QuickAndSlow.reach(limited);
    true;
  | LimitedCompleted((_, state)) =>
    let samples =
      Id.Map.data(EvaluatorState.get_probes(state)) |> List.concat;
    if (List.is_empty(samples)) {
      QCheck.Test.fail_report("Probing every expression produced no samples");
    };
    QuickAndSlow.reach(checked);
    List.for_all(
      samples,
      ~f=(s: Sample.t) => {
        if (has_closure(s.value)) {
          QuickAndSlow.reach(closures);
        };
        check_sample(s);
      },
    );
  };

let sample_law = (~quick, ~count, ~closures, name, programs) => {
  open QuickAndSlow;
  let checked = aim(~minimum=count * 9 / 10, "programs with samples");
  let closures = aim(~minimum=closures, "samples with closures");
  let limited = aim(~maximum=count / 10, "step limits");
  law(
    ~quick,
    ~count,
    ~aims=[checked, closures, limited],
    "Probe samples are final and keep their classification when closed: "
    ++ name,
    programs,
    check_probes(checked, closures, limited),
  );
};

let sample_laws =
  sample_law(
    ~quick=50,
    ~count=500,
    ~closures=50,
    "any expressions",
    QCheck_Util.arb_exp_full(~fuel=2, ~size=5, ()),
  )
  /* Any expressions seldom choose a branch or finish a call. */
  @ sample_law(
      ~quick=2,
      ~count=300,
      ~closures=300,
      "programs that run",
      Programs.arb({
        ...Programs.running,
        shadows: true,
        stuck: true,
        size: 2,
      }),
    );

/* The probe and the displayed result both distinguish functions from
   stuck expressions, including inside a container. */
let example = ((src, expected)) =>
  test_case(
    src,
    `Quick,
    () => {
      let samples = get_all_samples("^^probe(" ++ src ++ ")");
      check(int, "one sample", 1, List.length(samples));
      check(
        bool,
        "sample",
        expected,
        ValueChecker.is_value(List.hd_exn(samples).value),
      );
      check(
        bool,
        "result",
        expected,
        ValueChecker.is_value(parse_and_evaluate(src)),
      );
    },
  );

let examples = [
  ("1 + 2", true),
  ("fun x -> x", true),
  ("typfun a -> 1", true),
  ("let f = fun x -> f(x) in f", true),
  ("let x = fun y -> x in x", true),
  ("[fun x -> x, fun y -> y]", true),
  ("(1, [2])", true),
  ("if true then 1 + 2 else 0", true),
  ("{ let x = (); let ? = ? }", false),
  ("if ? then 1 else 2", false),
  ("let y = 1 in if ? then y else 2", false),
  ("[if ? then 1 else 2]", false),
  ("(1, (if ? then 1 else 2))", false),
  ("[[if ? then 1 else 2]]", false),
  ("(1, case ? | 1 => 2 end)", false),
];

let deferred_ap_classification =
  test_case(
    "DeferredAp with an unevaluated argument is Expr, not Value",
    `Quick,
    () => {
      let (uneval, evaled) = {
        open IdTagged.FreshGrammar.Exp;
        let fn = builtin_fun("string_concat");
        (
          deferred_ap(fn, [deferral(InAp), parse_exp({|"a" ++ "b"|})]),
          deferred_ap(fn, [deferral(InAp), string("a")]),
        );
      };
      check(
        bool,
        "unevaluated deferred ap classify is Expr",
        true,
        Poly.equal(ValueChecker.classify(uneval), ValueChecker.Expr),
      );
      check(
        bool,
        "unevaluated deferred ap is not a value",
        false,
        ValueChecker.is_value(uneval),
      );
      check(
        bool,
        "unevaluated deferred ap check_value is Expr",
        true,
        Poly.equal(
          ValueChecker.check_value(Environment.empty, uneval),
          ValueChecker.Expr,
        ),
      );
      check(
        bool,
        "evaluated deferred ap classify is Value",
        true,
        Poly.equal(ValueChecker.classify(evaled), ValueChecker.Value),
      );
      check(
        bool,
        "evaluated deferred ap check_value is Value",
        true,
        Poly.equal(
          ValueChecker.check_value(Environment.empty, evaled),
          ValueChecker.Value,
        ),
      );
    },
  );

let tests = (
  "ValueChecker",
  [deferred_ap_classification] @ List.map(examples, ~f=example) @ sample_laws,
);
