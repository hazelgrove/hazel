open Language;

/* Goals hold the values of the program's definitions, so every text the
 * prover shows or writes must have them folded back to their names. Over
 * a few programs, each row's goal and facts, each offered step, the patch
 * it writes and each obligation is printed, and none may have a `fix` or
 * more `fun`s than the theorem's own source. */

module Fixture = Test_StepperView.Fixture;
module Picker = Web.StepperPicker;
module Rows = Web.StepperRows;

let print = Test_ProofMap.print_exp;

let count = (word: string, s: string): int => {
  let re = Str.regexp("\\b" ++ word ++ "\\b");
  let rec go = (from, n) =>
    switch (Str.search_forward(re, s, from)) {
    | i => go(i + 1, n + 1)
    | exception Stdlib.Not_found => n
    };
  go(0, 0);
};

/* What the stepper shows at `row`, and the patch each step it offers
 * there writes. */
let row_texts = (f: Fixture.t, row: Rows.t): list(string) =>
  switch (row.goal, Rows.ctx(row)) {
  | (Some(_), Some(_)) =>
    let goal = Fixture.goal(f, row);
    let patches =
      Picker.Goal.step_ids(goal)
      |> List.filter_map(~f=id => Exp.find_by_id(id, goal.written))
      |> List.filter_map(~f=node =>
           switch (
             Picker.write(
               row,
               {
                 at: Picker.Goal.target(goal, Node(node)),
                 step: Proof.fresh(EvalStep),
               },
             )
           ) {
           | ProofPatch({replacement, _}) =>
             Some(Test_StepperView.written(replacement))
           | _ => None
           }
         );
    [Test_StepperView.goal(row)]
    @ List.map(~f=snd, Test_StepperView.facts(row))
    @ Test_StepperView.offered(goal)
    @ patches;
  | (None, _)
  | (_, None) => []
  };

let obligation_texts = (~name: string, src: string): list(string) => {
  let (pm, proof) = Test_ProofMap.Harness.run_named(name, src);
  ProofMap.obligations_of_proof(pm, proof)
  |> List.map(~f=ob =>
       print(Shown.exp(Web.Obligations.shown_goal(~proof_map=pm, ob)))
     );
};

let check_program = (~name="t", src: string) => {
  let theorem =
    switch (Str.search_forward(Str.regexp_string("theorem "), src, 0)) {
    | i => String.sub(src, ~pos=i, ~len=String.length(src) - i)
    | exception Stdlib.Not_found => Alcotest.fail("no theorem")
    };
  let funs = count("fun", theorem);
  let f = Fixture.mk(~name, src);
  let texts =
    List.concat_map(~f=row_texts(f), Fixture.all(f))
    @ obligation_texts(~name, src);
  Alcotest.(check(bool))(
    "some text is checked",
    true,
    !List.is_empty(texts),
  );
  List.iter(
    texts,
    ~f=text => {
      Alcotest.(check(int))("`fix`s in " ++ text, 0, count("fix", text));
      Alcotest.(check(bool))(
        "no more `fun`s than the theorem in " ++ text,
        true,
        count("fun", text) <= funs,
      );
    },
  );
};

let last_hole = (f: Fixture.t): Rows.t =>
  switch (
    List.filter(Fixture.all(f), ~f=(row: Rows.t) =>
      switch (row.kind) {
      | Hole => true
      | End
      | Step(_) => false
      }
    )
    |> Util.ListUtil.last_opt
  ) {
  | Some(row) => row
  | None => Alcotest.fail("no hole")
  };

/* Each step offered at the last hole of `template`, written `%%` there,
 * read back checks with no mark and moves the goal on. */
let check_round_trip = (template: string) => {
  let fill = proof =>
    Str.global_replace(Str.regexp_string("%%"), proof, template);
  let f = Fixture.mk(fill("?"));
  let hole = last_hole(f);
  let before = Test_StepperView.goal(hole);
  let goal = Fixture.goal(f, hole);
  let patches =
    Picker.Goal.step_ids(goal)
    |> List.filter_map(~f=id => Exp.find_by_id(id, goal.written))
    |> List.filter_map(~f=node =>
         switch (
           Picker.write(
             hole,
             {
               at: Picker.Goal.target(goal, Node(node)),
               step: Proof.fresh(EvalStep),
             },
           )
         ) {
         | ProofPatch({replacement, _}) =>
           Some(Test_StepperView.written(replacement))
         | _ => None
         }
       );
  Alcotest.(check(bool))(
    "some step is offered",
    true,
    !List.is_empty(patches),
  );
  List.iter(
    patches,
    ~f=patch => {
      let f = Fixture.mk(fill(patch ++ "; ?"));
      List.iter(Fixture.all(f), ~f=(row: Rows.t) =>
        switch (row.entry) {
        | Some({marks: [_, ..._] as marks, _}) =>
          Alcotest.fail(
            patch
            ++ " is marked: "
            ++ String.concat(~sep=", ", List.map(~f=ProofMark.show, marks)),
          )
        | Some(_)
        | None => ()
        }
      );
      let after = Test_StepperView.goal(last_hole(f));
      Alcotest.(check(bool))(
        patch ++ " moves the goal on from " ++ before,
        false,
        String.equal(before, after),
      );
    },
  );
};

let len_app = {|let len = fun xs -> case xs | [] => 0 | _ :: t => 1 + len(t) end in
let app = fun (xs, ys) -> case xs | [] => ys | x :: t => x :: app((t, ys)) end in
theorem t = forall xs: [Int] -> forall ys: [Int] -> len(app((xs, ys))) == len(xs) + len(ys) proof
induction xs
| [] => step; step; step; algebra len(ys) end
| x :: t => at len(app((x :: t, ys))) do step; step end; step; at len(x :: t) do step end; ?
end in t|};

let tests = (
  "ShownText",
  [
    Alcotest.test_case("induction over recursive definitions", `Quick, () =>
      check_program(len_app)
    ),
    Alcotest.test_case("a builtin's recursive call", `Quick, () =>
      check_program(
        "let add = fun (acc, x) -> acc + x in theorem t = forall h: Int -> forall l: [Int] -> forall a: Int -> fold_left(h :: l, add, a) == fold_left(l, add, a + h) proof at fold_left(h :: l, add, a) do step end; ? in t",
      )
    ),
    Alcotest.test_case(
      "a lambda argument to a higher-order definition", `Quick, () =>
      check_program(
        "let twice = fun f -> fun x -> f(f(x)) in theorem t = twice(fun y -> y + 1)(3) == 5 proof ? in t",
      )
    ),
    Alcotest.test_case(
      "an assumed applied lambda stays as written beside a call of the same function",
      `Quick,
      () => {
        let f =
          Fixture.mk(
            "let inc = fun x -> x + 1 in theorem t = forall n: Int -> (fun x -> x + 1)(n) == 2 ==> inc(n) == 2 proof assume h = (fun x -> x + 1)(n) == 2 => ? in t",
          );
        let hole =
          switch (
            List.find(Fixture.all(f), ~f=(row: Rows.t) =>
              switch (row.kind) {
              | Hole => true
              | End
              | Step(_) => false
              }
            )
          ) {
          | Some(row) => row
          | None => Alcotest.fail("no hole")
          };
        Alcotest.(check(string))(
          "the goal",
          "inc(n) == 2",
          Test_StepperView.goal(hole),
        );
        Alcotest.(check(list(pair(string, string))))(
          "the hypothesis",
          [("h", "(fun x -> x + 1)(n) == 2")],
          Test_StepperView.facts(hole),
        );
      },
    ),
    Alcotest.test_case(
      "a written step reads back: recursive definitions", `Quick, () =>
      check_round_trip(
        {|let len = fun xs -> case xs | [] => 0 | _ :: t => 1 + len(t) end in
let app = fun (xs, ys) -> case xs | [] => ys | x :: t => x :: app((t, ys)) end in
theorem t = forall xs: [Int] -> forall ys: [Int] -> len(app((xs, ys))) == len(xs) + len(ys) proof
induction xs
| [] => ?
| x :: t => at len(app((x :: t, ys))) do step end; %%
end in t|},
      )
    ),
    Alcotest.test_case(
      "a written step reads back: a builtin's recursive call", `Quick, () =>
      check_round_trip(
        "let add = fun (acc, x) -> acc + x in theorem t = forall h: Int -> forall l: [Int] -> forall a: Int -> fold_left(h :: l, add, a) == fold_left(l, add, a + h) proof %% in t",
      )
    ),
    Alcotest.test_case(
      "a written step reads back: a lambda argument", `Quick, () =>
      check_round_trip(
        "let twice = fun f -> fun x -> f(f(x)) in theorem t = twice(fun y -> y + 1)(3) == 5 proof %% in t",
      )
    ),
    Alcotest.test_case(
      "a rule picked at a call writes no body, and reads back",
      `Quick,
      () => {
        let template = {|let len = fun xs -> case xs | [] => 0 | _ :: t => 1 + len(t) end in
theorem t = forall t: [Int] -> forall ys: [Int] -> len(t @ ys) == len(t) + len(ys) ==> 1 + len(t @ ys) == 1 + len(t) + len(ys) proof
forall t => forall ys => assume h = len(t @ ys) == len(t) + len(ys) => %% in t|};
        let fill = proof =>
          Str.global_replace(Str.regexp_string("%%"), proof, template);
        let f = Fixture.mk(fill("?"));
        let hole = last_hole(f);
        let goal = Fixture.goal(f, hole);
        let written =
          switch (
            Picker.write(
              hole,
              {
                at:
                  Picker.Goal.target(
                    goal,
                    Node(Test_StepperView.Picking.node(goal, "len(t @ ys)")),
                  ),
                step:
                  Proof.fresh(
                    Picker.Terms.axiom_step(~direction=Right, ~equality="h"),
                  ),
              },
            )
          ) {
          | ProofPatch({replacement, _}) =>
            Test_StepperView.written(replacement)
          | _ => Alcotest.fail("not a proof patch")
          };
        Alcotest.(check(string))(
          "written",
          "at $e($e) do rewrite h end end",
          written,
        );
        let (pm, proof) =
          Test_ProofMap.Harness.run_named("t", fill(written ++ "; ?"));
        Alcotest.(check(bool))(
          "read back, it finds its call",
          false,
          Test_ProofMap.has_mark_kind(
            pm,
            proof,
            fun
            | ProofMark.PatternNotFound(_) => true
            | _ => false,
          ),
        );
      },
    ),
    Alcotest.test_case("Assume writes the antecedent by name", `Quick, () =>
      Alcotest.(check(string))(
        "written",
        "assume h = f(n) == 2 => ?",
        Test_StepperView.Picking.writes(
          Picker.Strategies.intros(
            Test_StepperView.Picking.root_goal(
              "let f = fun x -> x + 1 in theorem t = forall n: Int -> f(n) == 2 ==> f(n) + 0 == 2 proof forall n => ? in t",
            ),
          ),
          "Assume",
        ),
      )
    ),
    Alcotest.test_case(
      "a selector naming a function finds it in the goal",
      `Quick,
      () => {
        let (pm, proof) =
          Test_ProofMap.Harness.run_named(
            "t",
            "let rev = fun xs -> case xs | [] => [] | x :: t => rev(t) @ [x] end in theorem t = rev([]) == [] proof at rev do step end; ? in t",
          );
        Alcotest.(check(bool))(
          "found",
          false,
          Test_ProofMap.has_mark_kind(
            pm,
            proof,
            fun
            | ProofMark.PatternNotFound(_) => true
            | _ => false,
          ),
        );
      },
    ),
    Alcotest.test_case("unfolding a definition that calls others", `Slow, () =>
      check_program(
        ~name="step_beta",
        Test_Milestone_STLC.program(
          Test_Milestone_STLC.lemma_step_beta ++ "step_beta",
        ),
      )
    ),
  ],
);
