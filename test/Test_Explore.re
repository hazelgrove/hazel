open Alcotest;
open Language;
open Test_Evaluator_Prelude;
open Test_ProofMap.Harness;

/* `explore <exp> end`: a stepper on <exp> with no goal to reach, whose
 * steps are written as `explore <exp> proof <steps> end`, and which can be
 * promoted to a theorem. Ported from Nishant's explore-keyword branch,
 * whose editing and statics tests are the first ones here. */

let parse_zipper = Test_EditorTransform.parse_zipper;
let zipper_term = Test_EditorTransform.zipper_term;
let serialize = Test_EditorTransform.serialize;

/* The first explore in `e`. */
let find_explore = (e: Exp.t): option(Exp.t) => {
  let found = ref(None);
  let _: Exp.t =
    Exp.map_term(
      ~f_exp=
        (continue, e: Exp.t) => {
          switch (e.term) {
          | Explore(_) when Option.is_none(found^) => found := Some(e)
          | _ => ()
          };
          continue(e);
        },
      e,
    );
  found^;
};

let explore_of = (e: Exp.t): (Exp.t, Proof.t) =>
  switch (find_explore(e)) {
  | Some({term: Explore(body, steps), _}) => (body, steps)
  | _ => fail("no explore in " ++ Exp.show(e))
  };

/* Where the steps of the program's explore got to. */
let landed = (src: string): (Exp.t, list(ProofMark.t)) => {
  let (state, _, elab) = eval_with_proof(parse_exp(src));
  let (_, steps) = explore_of(elab);
  let proof_map = EvaluatorState.get_proof_map(state);
  switch (ProofMap.lookup(Proof.rep_id(steps), proof_map)) {
  | Some({outgoing: Some(out), _}) => (
      out,
      ProofMap.error_ids(proof_map)
      |> List.concat_map(~f=id => ProofMap.marks_of(id, proof_map)),
    )
  | _ => fail("no goal recorded for the steps of " ++ src)
  };
};

let check_landed = (name, src, expected) =>
  test_case(
    name,
    `Quick,
    () => {
      let (out, marks) = landed(src);
      check(string, "where the steps got to", expected, print_exp(out));
      check(int, "marks", 0, List.length(marks));
    },
  );

/* The program after its explore's "make theorem" export. */
let promoted = (src: string): string => {
  let z = parse_zipper(src);
  let term = zipper_term(z);
  let (info_map, elab) = statics_and_elab(term);
  let (_, state) =
    Evaluator.evaluate(~statics=info_map, ~env=Builtins.env_init, elab);
  let explore_id =
    switch (find_explore(term)) {
    | Some(e) => Exp.rep_id(e)
    | None => fail("no explore in " ++ src)
    };
  switch (
    Web.Theorems.Export.theorem(
      ~info_map,
      ~proof_map=EvaluatorState.get_proof_map(state),
      explore_id,
    )
  ) {
  | Some(patch) =>
    Haz3lcore.EditorTransform.apply_patch(z, patch) |> serialize
  | None => fail("no theorem to export from " ++ src)
  };
};

/* The status of theorem `name` in `src`. */
let status = (name: string, src: string): ProofMap.full_status => {
  let (state, _, elab) = eval_with_proof(parse_exp(src));
  ProofMap.full_status_of_proof(
    EvaluatorState.get_proof_map(state),
    proof_of_named(name, elab),
  );
};

let check_promoted = (name, src, expected) =>
  test_case(
    name,
    `Quick,
    () => {
      let out = promoted(src);
      check(string, "promoted program", expected, out);
      check(
        bool,
        "the theorem is proven",
        true,
        Poly.equal(status("explored", out), Proven),
      );
    },
  );

let editing_tests = [
  test_case(
    "Explore term supports an infix expression",
    `Quick,
    () => {
      let z =
        Test_Editing.mk({|explore 2 + 3 end¦|})
        |> Test_Editing.perform(Haz3lcore.Zipper.init());
      switch (zipper_term(z).term) {
      | Explore(_, {term: EmptyHole, _}) => ()
      | _ => fail("Expected Explore, got " ++ Exp.show(zipper_term(z)))
      };
    },
  ),
  test_case(
    "Theorem body may contain explore",
    `Quick,
    () => {
      let z =
        Test_Editing.mk({|theorem matt = 0 == 0 proof ? in explore x end;¦|})
        |> Test_Editing.perform(Haz3lcore.Zipper.init());
      switch (zipper_term(z).term) {
      | Theorem(_, _, _, {term: Seq({term: Explore(_), _}, _), _}) => ()
      | _ => fail("Expected Theorem, got " ++ Exp.show(zipper_term(z)))
      };
    },
  ),
  test_case(
    "Typing proof inside an explore gives it steps",
    `Quick,
    () => {
      let z =
        Test_Editing.mk({|explore 1 + 2 proof step end¦|})
        |> Test_Editing.perform(Haz3lcore.Zipper.init());
      switch (zipper_term(z).term) {
      | Explore(_, {term: EvalStep, _}) => ()
      | _ =>
        fail(
          "Expected Explore with a step, got " ++ Exp.show(zipper_term(z)),
        )
      };
    },
  ),
  test_case(
    "An explore without steps has the same hole on every parse",
    `Quick,
    () => {
      let hole = src => {
        let e = parse_exp(src);
        let (_, steps) = explore_of(e);
        (Exp.rep_id(Option.value_exn(find_explore(e))), steps);
      };
      let (id, steps) = hole("explore 1 + 2 end");
      check(
        bool,
        "derived from the explore's id",
        true,
        Proof.is_explore_hole(~explore_id=id, steps),
      );
    },
  ),
];

let checking_tests = [
  check_landed(
    "A step on a closed expression",
    "explore 1 + 2 proof step end",
    "3",
  ),
  check_landed(
    "A focused step on an expression over a free variable",
    "explore (1 + 2) * x proof from 1 + 2 do step end end",
    "3 * x",
  ),
  check_landed(
    "An explore with no steps stays where it is",
    "explore 1 + 2 end",
    "1 + 2",
  ),
  check_landed(
    "A let-bound variable is not assumed",
    "let y = 4 in explore (1 + 2) * y proof from 1 + 2 do step end end",
    "3 * y",
  ),
];

let writing_tests = [
  test_case(
    "The first step written into an explore gives it a proof",
    `Quick,
    () => {
      let z = parse_zipper("explore 1 + 2 end");
      let (_, steps) = explore_of(zipper_term(z));
      let out =
        Haz3lcore.EditorTransform.apply_patch(
          z,
          Haz3lcore.EditorTransform.mk_proof_patch(
            ~target_id=Proof.rep_id(steps),
            Proof.fresh(EvalStep),
          ),
        )
        |> serialize;
      check(string, "program", "explore 1 + 2 proof step end", out);
    },
  ),
];

let promote_tests = [
  check_promoted(
    "A closed explore promotes to a theorem",
    "explore 1 + 2 proof step end",
    {|theorem explored = 1 + 2 == 3 proof
  from 1 + 2 do step end;
  rewrite refl end
in
?|},
  ),
  check_promoted(
    "The explore's assumptions become foralls, and what follows it the body",
    "explore (1 + 2) * x proof from 1 + 2 do step end end; 5",
    /* The printer parenthesizes every type it ascribes. */
    {|theorem explored = forall x : (Int) -> (1 + 2) * x == 3 * x proof
  from (1 + 2) * x do from 1 + 2 do step end end;
  rewrite refl end
in 5|},
  ),
  check_promoted(
    "An explore in a let's body promotes without parentheses",
    "let double = fun n -> n + n in explore double(x) proof step end; 5",
    {|let double = fun n -> n + n in theorem explored = forall x -> double(x) == x + x proof
  from double(x) do step end;
  rewrite refl end
in 5|},
  ),
  test_case(
    "Nothing to promote without steps",
    `Quick,
    () => {
      let z = parse_zipper("explore 1 + 2 end");
      let term = zipper_term(z);
      let (info_map, elab) = statics_and_elab(term);
      let (_, state) =
        Evaluator.evaluate(~statics=info_map, ~env=Builtins.env_init, elab);
      check(
        bool,
        "no export",
        true,
        Option.is_none(
          Web.Theorems.Export.theorem(
            ~info_map,
            ~proof_map=EvaluatorState.get_proof_map(state),
            Exp.rep_id(Option.value_exn(find_explore(term))),
          ),
        ),
      );
    },
  ),
];

let tests = [
  ("Explore.Editing", editing_tests),
  ("Explore.Checking", checking_tests),
  ("Explore.Writing", writing_tests),
  ("Explore.Promote", promote_tests),
];
