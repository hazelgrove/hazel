open Alcotest;
open Language;
open Test_Evaluator_Prelude;
open Test_ProofMap.Harness;
open Poly;

/* Definedness gates.
 *
 * Structural totality (Totality.re) refuses possibly-divergent
 * instantiations/scrutinees with marks; the domain scan
 * (DomainConditions.re) turns partial-primitive applications into
 * ordinary boolean obligations. */

let check_count = (msg, expected, obs) =>
  Alcotest.check(Alcotest.int, msg, expected, List.length(obs));

/* An open instantiation containing division: `x := y / z` scans to the
 * denominator condition `z != 0`, which stays Pending (open goals are
 * never evaluated). */
let test_open_division_instantiation_pending = () => {
  let src = {|theorem u = forall y -> forall z -> y / z == y / z proof at y / z == y / z do rewrite refl end end in u|};
  let (pm, proof, obs) = obligations(src);
  check_count("one scanned obligation", 1, obs);
  switch (obs) {
  | [ob] =>
    check_exp("the obligation is the denominator", "z != 0", ob.goal);
    Alcotest.check(
      Alcotest.bool,
      "the obligation is pending",
      true,
      Obligation.is_pending(ob),
    );
  | _ => ()
  };
  switch (ProofMap.full_status_of_proof(pm, proof)) {
  | ProvenModulo([_]) => ()
  | other =>
    Alcotest.fail(
      "expected ProvenModulo with one obligation, got: "
      ++ ProofMap.show_full_status(other),
    )
  };
};

/* A parenthesized inner binder. `EditorTransform` wraps a spliced
 * sub-term in `Parens` whenever it shares a segment level with
 * siblings. Binder peeling must look through the parens, or the inner
 * binder is never peeled. */
let test_parenthesized_binder_still_peels = () => {
  let src = {|theorem t = forall y -> (forall z -> y + z == y + z) proof at y + z == y + z do rewrite refl end end in t|};
  let (pm, proof, _) = obligations(src);
  switch (ProofMap.full_status_of_proof(pm, proof)) {
  | ProofMap.Proven => ()
  | other =>
    Alcotest.fail(
      "expected fully Proven, got: " ++ ProofMap.show_full_status(other),
    )
  };
};

/* --- Instantiations that need nothing ------------------------------- */

/* The common instantiations, a quantified variable or a sum of them,
 * emit no marks and no obligations. */
let test_instantiation_exemption_var = () => {
  let src = {|theorem t = forall x -> x == x proof at x == x do rewrite refl end end in t|};
  let (pm, proof, obs) = obligations(src);
  check_count("x := x emits zero obligations", 0, obs);
  Alcotest.check(
    Alcotest.bool,
    "no divergence mark",
    false,
    has_mark_kind(pm, proof, is_divergent_instantiation),
  );
  Alcotest.check(
    Alcotest.bool,
    "fully Proven",
    true,
    ProofMap.full_status_of_proof(pm, proof) == ProofMap.Proven,
  );
};

let test_instantiation_exemption_total_ops = () => {
  let src = {|theorem t = forall a -> forall b -> a + b == a + b proof at a + b == a + b do rewrite refl end end in t|};
  let (pm, proof, obs) = obligations(src);
  check_count("x := a + b emits zero obligations", 0, obs);
  Alcotest.check(
    Alcotest.bool,
    "fully Proven",
    true,
    ProofMap.full_status_of_proof(pm, proof) == ProofMap.Proven,
  );
};

/* --- Totality refusal -------------------------------------------------- */

/* Instantiating at a call of a general-recursive function is refused:
 * divergence is never an obligation. */
let test_divergent_instantiation_refused = () => {
  let src = {|let f = fun n -> if n > 0 then f(n - 1) else 0 in theorem t = f(1) == f(1) proof at f(1) == f(1) do rewrite refl end end in t|};
  let (pm, proof, obs) = obligations(src);
  Alcotest.check(
    Alcotest.bool,
    "PossiblyDivergentInstantiation mark is emitted",
    true,
    has_mark_kind(pm, proof, is_divergent_instantiation),
  );
  check_count("a refused step incurs no obligations", 0, obs);
  Alcotest.check(
    Alcotest.option(bool),
    "the refused proof is not proven",
    None,
    ProofMap.status_of_proof(pm, proof),
  );
};

/* The same recursive call inside an eval step is fine: eval steps
 * preserve denotation and have no gates. */
let test_recursive_call_in_eval_step_ungated = () => {
  let src = {|let f = fun n -> if n > 0 then f(n - 1) else 0 in theorem t = f(1) == 0 proof at f(1) do step end in t|};
  let (pm, proof, obs) = obligations(src);
  check_count("eval step incurs no obligations", 0, obs);
  Alcotest.check(
    Alcotest.bool,
    "no divergence mark on an eval step",
    false,
    has_mark_kind(pm, proof, is_divergent_instantiation),
  );
};

/* --- Float division is total ----------------------------------------- */

/* Float division is IEEE-total: `1. /. 0.` is the value infinity.
 * Instantiating at it emits no obligation and no refusal. */
let test_float_division_is_total = () => {
  let src = {|theorem t = 1. /. 0. == 1. /. 0. proof at 1. /. 0. == 1. /. 0. do rewrite refl end end in t|};
  let (pm, proof, obs) = obligations(src);
  check_count("float division emits zero obligations", 0, obs);
  Alcotest.check(
    Alcotest.bool,
    "no divergence mark",
    false,
    has_mark_kind(pm, proof, is_divergent_instantiation),
  );
  Alcotest.check(
    Alcotest.bool,
    "fully Proven",
    true,
    ProofMap.full_status_of_proof(pm, proof) == ProofMap.Proven,
  );
};

/* --- Eval steps stay free --------------------------------------------- */

let test_eval_step_division_no_gate = () => {
  let src = {|theorem t = 4 / 2 == 2 proof at 4 / 2 do step end; at 2 == 2 do step end in t|};
  let (pm, proof, obs) = obligations(src);
  check_count("eval steps over division incur nothing", 0, obs);
  Alcotest.check(
    Alcotest.bool,
    "fully Proven",
    true,
    ProofMap.full_status_of_proof(pm, proof) == ProofMap.Proven,
  );
};

/* --- Scan coverage: builtins ------------------------------------------- */

/* `int_mod(a, b)` emits `b != 0`. */
let test_mod_builtin_condition = () => {
  let src = {|theorem t = forall a -> forall b -> int_mod(a, b) == int_mod(a, b) proof at int_mod(a, b) == int_mod(a, b) do rewrite refl end end in t|};
  let (_pm, _proof, obs) = obligations(src);
  check_count("one mod obligation", 1, obs);
  switch (obs) {
  | [ob] => check_exp("the condition is b != 0", "b != 0", ob.goal)
  | _ => ()
  };
};

/* Int power with a variable exponent emits `y >= 0` (NegativeExponent
 * is the error; Nat power would be total). */
let test_power_exponent_condition = () => {
  let src = {|theorem t = forall x -> forall y -> x ** y == x ** y proof at x ** y == x ** y do rewrite refl end end in t|};
  let (_pm, _proof, obs) = obligations(src);
  check_count("one exponent obligation", 1, obs);
  switch (obs) {
  | [ob] => check_exp("the condition is y >= 0", "y >= 0", ob.goal)
  | _ => ()
  };
};

/* `int_of_float` at a closed finite float: the `is_finite` condition is
 * emitted and discharges by closed evaluation. */
let test_of_float_is_finite_condition = () => {
  let src = {|theorem t = int_of_float(2.5) == int_of_float(2.5) proof at int_of_float(2.5) == int_of_float(2.5) do rewrite refl end end in t|};
  let (pm, proof, obs) = obligations(src);
  check_count("one is_finite obligation", 1, obs);
  Alcotest.check(
    Alcotest.bool,
    "discharged by closed evaluation",
    true,
    switch (obs) {
    | [ob] => ob.discharge == Obligation.Evaluated
    | _ => false
    },
  );
  Alcotest.check(
    Alcotest.bool,
    "fully Proven",
    true,
    ProofMap.full_status_of_proof(pm, proof) == ProofMap.Proven,
  );
};

/* Closed evaluation of a goal that hits a dynamic error ends at the
 * error, not at `true`; a goal with no error reaches its value. The step
 * count is capped, so that a loop that doesn't stop at the error fails at
 * once instead of running its fuel out. */
let test_closed_evaluation_stops_at_an_error = () => {
  let cap = 20;
  let evaluate = (src: string): (string, int) => {
    let steps = ref(0);
    let step: ProofCheck.step_fn =
      (~env, ~at, e) => {
        incr(steps);
        steps^ > cap ? None : Evaluator.Proofs.step(~env, ~at, e);
      };
    let result =
      ProofCheck.Discharge.evaluate(
        ~step,
        ~env=Builtins.env_init,
        elaborate(parse_exp(src)),
      );
    (print_exp(result), steps^);
  };
  List.iter(
    ~f=
      src => {
        let (result, steps) = evaluate(src);
        Alcotest.check(
          Alcotest.bool,
          src ++ " isn't true",
          false,
          result == "true",
        );
        Alcotest.check(
          Alcotest.bool,
          src ++ " stops at the error",
          true,
          steps <= 5,
        );
      },
    [
      "1 / 0 == 1",
      "(fun (x : Int) -> true)(1 / 0)",
      {|int_of_string("abc") == 1|},
    ],
  );
  List.iter(
    ~f=
      ((src, expected)) =>
        Alcotest.check(Alcotest.string, src, expected, fst(evaluate(src))),
    [
      ("if false then 1 / 0 == 1 else true", "true"),
      ("2 * 3 == 6", "true"),
      ("6 / 2 == 3", "true"),
      ("2 * 3 == 7", "false"),
    ],
  );
};

let tests = (
  "Evaluator.Definedness",
  [
    test_case(
      "closed evaluation stops at a dynamic error",
      `Quick,
      test_closed_evaluation_stops_at_an_error,
    ),
    test_case(
      "open instantiation with division stays Pending",
      `Quick,
      test_open_division_instantiation_pending,
    ),
    test_case(
      "instantiation at a quantified variable emits nothing",
      `Quick,
      test_instantiation_exemption_var,
    ),
    test_case(
      "instantiation at a total-op composition emits nothing",
      `Quick,
      test_instantiation_exemption_total_ops,
    ),
    test_case(
      "recursive-call instantiation is refused",
      `Quick,
      test_divergent_instantiation_refused,
    ),
    test_case(
      "recursive call inside an eval step is ungated",
      `Quick,
      test_recursive_call_in_eval_step_ungated,
    ),
    test_case(
      "float division is IEEE-total: no obligation, no refusal",
      `Quick,
      test_float_division_is_total,
    ),
    test_case(
      "eval steps over division stay free",
      `Quick,
      test_eval_step_division_no_gate,
    ),
    test_case("mod builtin emits b != 0", `Quick, test_mod_builtin_condition),
    test_case(
      "int power emits exponent >= 0",
      `Quick,
      test_power_exponent_condition,
    ),
    test_case(
      "int_of_float emits is_finite, closed-evaluated",
      `Quick,
      test_of_float_is_finite_condition,
    ),
    test_case(
      "a parenthesized binder still peels",
      `Quick,
      test_parenthesized_binder_still_peels,
    ),
  ],
);
