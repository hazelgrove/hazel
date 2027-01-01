open Haz3lcore;
open Language;

let settings = CoreSettings.on;

type report = {
  summary: string,
  overall: Grading.score,
};

let eval_bounded = (~step_limit=1000000, term: Exp.t) =>
  term
  |> CachedStatics.init_from_term(~settings, ~is_dynamic_term=false)
  |> ((x: CachedStatics.t) => x.elaborated)
  |> Evaluator.evaluate_and_limit(~step_limit, ~env=Builtins.env_init);

let evaluate_term = (term: Exp.t): option(Exp.t) =>
  switch (eval_bounded(term)) {
  | StepLimitExceeded => None
  | LimitedCompleted((result, _)) => Some(result)
  };

let evaluate_tests =
    (~step_limit=1000000, ~on_timeout=() => None, term: Exp.t)
    : option(TestResults.t) =>
  switch (eval_bounded(~step_limit, term)) {
  | StepLimitExceeded => on_timeout()
  | LimitedCompleted((_, state)) =>
    state |> EvaluatorState.get_tests |> TestResults.mk_results |> Option.some
  };

let grade_code_editors =
    (~step_limit=1000000, ~on_timeout=() => None, eds: CodeExercise.eds)
    : CodeGrading.GradingReport.t => {
  let stitched_tests =
    CodeExercise.stitch_term(eds)
    |> CodeExercise.map_stitched((_, { term, _ }: CodeExercise.TermItem.t) =>
         evaluate_tests(~step_limit, ~on_timeout, term)
       );
  CodeGrading.GradingReport.mk(eds, ~stitched_tests);
};

/* Count (correct, total) nodes across every tree in the verified proof.
   Total includes every node; correct counts only nodes with res = Correct. */
let count_verified_tree = (verified: DrvGrading.VerifiedTree.t): (int, int) => {
  let all_nodes = verified |> List.concat_map(~f=Util.Tree.flatten);
  List.fold_left(
    ~f=
      ((c, t), info: DrvGrading.VerifiedTree.info) =>
        switch (info.res) {
        | Correct => (c + 1, t + 1)
        | _ => (c, t + 1)
        },
    ~init=(0, 0),
    all_nodes,
  );
};

/* All-or-nothing scoring: full credit only if the derivation has at least
   one node and every node is Correct; otherwise 0. */
let score_of_verified_tree =
    (spec: DerivationExercise.spec, verified: DrvGrading.VerifiedTree.t)
    : Grading.score => {
  let (correct, total) = count_verified_tree(verified);
  let max = float_of_int(spec.max_points);
  let all_correct = total > 0 && correct == total;
  (all_correct ? max : 0., max);
};

let grade_derivation =
    (
      spec: DerivationExercise.spec,
      persistent_state: DerivationExercise.persistent_state,
    )
    : report => {
  let zipper_spec: DerivationExercise.spec =
    DerivationExercise.of_persistent(persistent_state);
  let editors: DerivationExercise.eds =
    DerivationExercise.mapi(zipper_spec, pos =>
      Editor.Model.mk(~root=DerivationExercise.root_of_pos(pos))
    );
  let stitched = DerivationExercise.stitch_term(editors);
  let stitched_results: DerivationExercise.stitched(option(Exp.t)) =
    DerivationExercise.map_stitched(
      (_, term_item: DerivationExercise.TermItem.t) =>
        evaluate_term(term_item.term),
      stitched,
    );
  let verified = DrvGrading.VerifiedTree.mk(editors, ~stitched_results);
  let (correct, total) = count_verified_tree(verified);
  let (earned, max) = score_of_verified_tree(spec, verified);
  let summary =
    sprintf(
      "Derivation: %.1f/%.1f (%d/%d nodes correct)\n",
      earned,
      max,
      correct,
      total,
    );
  {
    summary,
    overall: (earned, max),
  };
};

let grade_theorem = (spec: TheoremExercise.spec, persistent_state): report => {
  let max = float_of_int(spec.max_points);
  let { prelude, lemmas, theorem }: TheoremExerciseMode.Model.cells =
    TheoremExerciseMode.Model.unpersist(~settings, spec, persistent_state).
      cells;
  let term = (cell: CellEditor.Model.t) =>
    MakeTerm.from_zip_for_sem(cell.editor.editor.state.zipper, ~root=Exp).
      term;
  let prelude = term(prelude);
  let (scratch, _) =
    TheoremExerciseMode.stitch(
      ~prelude,
      ~lemmas=term(lemmas),
      ~theorem=term(theorem),
    );
  let { info_map, _ }: CachedStatics.t =
    CachedStatics.init_from_term(~settings, ~is_dynamic_term=false, scratch);
  let redefinitions =
    Redefinitions.message(~prelude, ~scratch, info_map)
    |> Option.value_map(~default="", ~f=message =>
         Redefinitions.to_string(message) ++ "\n"
       );
  {
    summary:
      sprintf(
        "Theorem: manual grading required (%.0f points possible)\n",
        max,
      )
      ++ redefinitions,
    overall: (0., max),
  };
};
