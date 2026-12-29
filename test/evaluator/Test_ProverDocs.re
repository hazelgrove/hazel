open Alcotest;
open Language;
open Test_Evaluator_Prelude;
open Test_ProofMap.Harness;

/* The prover's documentation slides tell the reader what each theorem
 * on them shows. These tests hold the checker to what the slides say. */

let read_slide = (file: string): string => {
  let path = Filename.concat("hazel-programs/docs/reference", file);
  let path =
    List.find(
      ~f=Stdlib.Sys.file_exists,
      [path, Filename.concat("../../..", path)],
    )
    |> Option.value(~default=path);
  let ic = Stdlib.open_in_bin(path);
  let text = Stdlib.really_input_string(ic, Stdlib.in_channel_length(ic));
  Stdlib.close_in(ic);
  text;
};

let status = (pm: ProofMap.t, proof: Proof.t): string =>
  Web.Obligations.Status.(label(of_proof(pm, proof)));

let theorem_names = (e: Exp.t): list(string) => {
  let names = ref([]);
  let f_exp = (continue, e: Exp.t) => {
    switch (e.term) {
    | Theorem(p, _, _, _) =>
      names := Option.to_list(pat_var_name(p)) @ names^
    | _ => ()
    };
    continue(e);
  };
  let _ = TermBase.Exp.map_term(~f_exp, e);
  List.rev(names^);
};

/* Every theorem on the slide, in order, with the status the slide's
 * text gives it. */
let slide = (file, expected: list((string, string))) =>
  test_case(
    file,
    `Quick,
    () => {
      let (state, _, elab) =
        read_slide(file) |> parse_exp |> eval_with_proof;
      let pm = EvaluatorState.get_proof_map(state);
      check(
        list(string),
        "the theorems",
        List.map(~f=fst, expected),
        theorem_names(elab),
      );
      List.iter(
        ~f=
          ((name, want)) =>
            check(
              string,
              name,
              want,
              status(pm, proof_of_named(name, elab)),
            ),
        expected,
      );
    },
  );

/* `rewrite or_true` at `8 / z > 0` incurs `z != 0`: open in
 * `div_open`, and discharged by the fact `nz` in `div_ok`. */
let test_division_conditions = () => {
  let (state, _, elab) =
    read_slide("prover-side-conditions.hz") |> parse_exp |> eval_with_proof;
  let pm = EvaluatorState.get_proof_map(state);
  let conditions = name =>
    ProofMap.obligations_of_proof(pm, proof_of_named(name, elab))
    |> List.map(~f=(ob: Obligation.t) =>
         print_exp(ob.goal)
         ++ " by "
         ++ (
           switch (Obligation.remote_fact(ob)) {
           | Some((fact, _)) => fact
           | None => Obligation.show_discharge(ob.discharge)
           }
         )
       );
  check(
    list(string),
    "div_open",
    ["z != 0 by Pending"],
    conditions("div_open"),
  );
  check(
    list(string),
    "div_ok",
    ["z > 0 by pos", "z != 0 by nz"],
    conditions("div_ok"),
  );
};

/* The standardness slide's `!!` circles: closed by evaluation, then
 * open. */
let test_standardness_conditions = () => {
  let (state, _, elab) =
    read_slide("prover-standardness.hz") |> parse_exp |> eval_with_proof;
  let pm = EvaluatorState.get_proof_map(state);
  let conditions = name =>
    ProofMap.obligations_of_proof(pm, proof_of_named(name, elab))
    |> List.map(~f=(ob: Obligation.t) =>
         print_exp(ob.goal) ++ " " ++ Obligation.show_discharge(ob.discharge)
       );
  check(
    list(string),
    "parse_ok",
    [{|!! int_of_string("3") Evaluated|}],
    conditions("parse_ok"),
  );
  check(
    list(string),
    "parse_open",
    [{|!! int_of_string("x") Pending|}],
    conditions("parse_open"),
  );
};

/* The standardness demo slides say what each open circle asks for, and
 * what closes the closed ones. */
let conditions_of = (file: string, name: string): list(string) => {
  let (state, _, elab) = read_slide(file) |> parse_exp |> eval_with_proof;
  let pm = EvaluatorState.get_proof_map(state);
  ProofMap.obligations_of_proof(pm, proof_of_named(name, elab))
  |> List.map(~f=(ob: Obligation.t) =>
       print_exp(ob.goal)
       ++ " by "
       ++ (
         switch (Obligation.remote_fact(ob)) {
         | Some((fact, _)) => fact
         | None => Obligation.show_discharge(ob.discharge)
         }
       )
     );
};

let test_standardness_demo_conditions = () => {
  let steps = conditions_of("prover-standardness-steps.hz");
  List.iter(
    ~f=
      ((name, want)) =>
        check(list(string), name, [want ++ " by Pending"], steps(name)),
    [
      ("by_rule", "!! count(n)"),
      ("by_algebra", "!! count(n)"),
      ("by_assume", "!! (count(n) > 0)"),
      ("by_cases", "!! (count(n) > 0)"),
      ("in_body", "!! x"),
    ],
  );
  check(list(string), "refl asks for nothing", [], steps("by_refl"));
  check(list(string), "nor does step", [], steps("by_step"));
  check(
    list(string),
    "nor a rule at the argument, once applied",
    [],
    steps("in_body_ok"),
  );
  let shown = conditions_of("prover-standardness-shown.hz");
  check(
    list(string),
    "untyped",
    ["!! (x > 0) by Pending"],
    shown("untyped"),
  );
  check(list(string), "judged", [], shown("judged"));
  check(
    list(string),
    "inv_open",
    ["n != 0 by Pending"],
    shown("inv_open"),
  );
  check(list(string), "inv_ok", ["n != 0 by nz"], shown("inv_ok"));
  let proving = conditions_of("prover-standardness-proving.hz");
  check(
    list(string),
    "last_open",
    ["!! last([1, 2]) by Pending"],
    proving("last_open"),
  );
  check(
    list(string),
    "last_two",
    ["!! last([1, 2]) by h"],
    proving("last_two"),
  );
  check(list(string), "quot", ["b != 0 by nz"], proving("quot"));
  check(
    list(string),
    "last_ok",
    ["!! last(x:: xs) by last_std"],
    conditions_of("prover-standardness-induction.hz", "last_ok"),
  );
  /* A proven equation may say more than evaluation does: `beyond`
   * equates a term that never finishes with a value, and that is
   * intended, with nothing left to prove. What has to hold is that no
   * term is proven equal to two different values: `bad`, which would
   * give `0 == -1`, stays unproven. */
  let why = conditions_of("prover-standardness-why.hz");
  check(list(string), "beyond", [], why("beyond"));
  check(
    list(string),
    "bad",
    ["!! loop(0) by Pending", "!! loop(0) by Pending"],
    why("bad"),
  );
};

/* Each "your turn" on the standardness slides has an answer: the slide
 * with `before` replaced by `after` proves the theorems named. */
let exercise = (file, before, after, proven: list(string)) =>
  test_case(
    "an answer to " ++ String.concat(~sep=", ", proven),
    `Quick,
    () => {
      let text = read_slide(file);
      check(
        bool,
        "the slide has the exercise",
        true,
        contains(text, before),
      );
      let (state, _, elab) =
        Str.global_substitute(Str.regexp_string(before), _ => after, text)
        |> parse_exp
        |> eval_with_proof;
      let pm = EvaluatorState.get_proof_map(state);
      List.iter(
        ~f=
          name =>
            check(
              string,
              name,
              "proven",
              status(pm, proof_of_named(name, elab)),
            ),
        proven,
      );
    },
  );

let exercises = [
  exercise(
    "prover-standardness-shown.hz",
    "forall a -> forall b -> a + b > 0 ==> a + b > 0",
    "forall a: Int -> forall b: Int -> a + b > 0 ==> a + b > 0",
    ["your_types"],
  ),
  exercise(
    "prover-standardness-shown.hz",
    "assume neg = n < 0 =>",
    "assume neg = n < 0 => have h = n != 0 proof rewrite nonzero_of_neg end =>",
    ["your_condition"],
  ),
  exercise(
    "prover-standardness-proving.hz",
    "have h = !!last([7, 8, 9]) proof ¿ =>",
    "have h = !!last([7, 8, 9]) proof at last([7, 8, 9]) do step end; at last([8, 9]) do step end; at last([9]) do step end; step =>",
    ["your_steps"],
  ),
  exercise(
    "prover-standardness-induction.hz",
    "!!penult(x :: y :: xs) proof ¿ in",
    "!!penult(x :: y :: xs) proof generalize y => generalize x => induction xs | [] => forall x => forall y => at y :: [] do step end; at x :: [y] do step end; at penult([x, y]) do step end; rewrite standard end | z :: t => forall x => forall y => at penult(x :: y :: z :: t) do step end; rewrite ih_t end end in",
    ["penult_std", "penult_ok"],
  ),
];

let tests = (
  "ProverDocs",
  [
    test_case(
      "the standardness slide's circles: closed, then open",
      `Quick,
      test_standardness_conditions,
    ),
    test_case(
      "the standardness demos' circles: what each asks, and what closes it",
      `Quick,
      test_standardness_demo_conditions,
    ),
    test_case(
      "the division slide's z != 0: open, then discharged by nz",
      `Quick,
      test_division_conditions,
    ),
    slide(
      "prover-theorems.hz",
      [("six", "proven"), ("seven", "refuted"), ("eight", "incomplete")],
    ),
    slide("prover-stepper.hz", [("try_it", "incomplete")]),
    slide(
      "prover-lemmas.hz",
      [("rev_one", "proven"), ("rev_two", "proven")],
    ),
    slide("prover-induction.hz", [("app_nil", "proven")]),
    slide(
      "prover-side-conditions.hz",
      [("div_open", "incomplete · 1 open"), ("div_ok", "proven")],
    ),
    slide(
      "prover-standardness.hz",
      [
        ("parse_ok", "proven"),
        ("parse_open", "incomplete · 1 open"),
        ("length_std", "proven"),
      ],
    ),
    slide(
      "prover-standardness-steps.hz",
      [
        ("add_zero", "proven"),
        ("by_rule", "incomplete · 1 open"),
        ("by_algebra", "incomplete · 1 open"),
        ("by_assume", "incomplete · 1 open"),
        ("by_cases", "incomplete · 1 open"),
        ("by_refl", "proven"),
        ("by_step", "proven"),
        ("in_body", "incomplete · 1 open"),
        ("in_body_ok", "proven"),
      ],
    ),
    slide(
      "prover-standardness-shown.hz",
      [
        ("add_zero", "proven"),
        ("untyped", "incomplete · 1 open"),
        ("typed", "proven"),
        ("judged", "proven"),
        ("inv_open", "incomplete · 1 open"),
        ("inv_ok", "proven"),
        ("your_types", "incomplete · 1 open"),
        ("your_condition", "incomplete · 1 open"),
      ],
    ),
    slide(
      "prover-standardness-proving.hz",
      [
        ("add_zero", "proven"),
        ("last_open", "incomplete · 1 open"),
        ("last_two", "proven"),
        ("quot", "proven"),
        ("quot_by_rule", "proven"),
        ("any_function", "proven"),
        ("your_steps", "incomplete · 1 open"),
      ],
    ),
    slide(
      "prover-standardness-induction.hz",
      [
        ("add_zero", "proven"),
        ("last_std", "proven"),
        ("last_ok", "proven"),
        ("penult_std", "incomplete"),
        ("penult_ok", "incomplete · 1 open"),
      ],
    ),
    slide(
      "prover-standardness-why.hz",
      [("beyond", "proven"), ("bad", "incomplete · 2 open")],
    ),
    slide(
      "prover-reference.hz",
      [
        ("app_nil", "proven"),
        ("app_nil_again", "proven"),
        ("shuffle", "proven"),
        ("acc", "proven"),
        ("div_pos", "proven"),
        ("div_neg", "proven"),
        ("sum_three", "proven"),
        ("sign_pos", "proven"),
        ("sign_le", "proven"),
      ],
    ),
  ]
  @ exercises,
);
