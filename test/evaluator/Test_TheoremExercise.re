open Alcotest;
open Language;
open Util;
open Test_StepperBase;

let term = z => Haz3lcore.MakeTerm.from_zip_for_sem(z, ~root=Exp).term;

let theorem_exercises =
  List.filter_map(
    Web.ExerciseSettings_base.exercises,
    ~f=
      fun
      | Web.Exercise.Theorem(spec) => Some(spec)
      | Code(_)
      | Derivation(_) => None,
  );

/* Use the saved exercise, including the instructor's actual definitions. */
let reverse_reverse = () =>
  List.find_map(theorem_exercises, ~f=spec =>
    String.equal(spec.module_name, "Ex_ReverseReverse")
      ? Some((term(spec.prelude), term(spec.theorem))) : None
  )
  |> Option.value_exn(~message="Reverse! Reverse! is missing");

let statics = Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)));

/* What the lemmas cell says of the names defined in it */
let message = (~prelude, lemmas) => {
  let (scratch, _) =
    Web.TheoremExerciseMode.stitch(
      ~prelude,
      ~lemmas,
      ~theorem=AtOnce.exp("()"),
    );
  Web.Redefinitions.message(~prelude, ~scratch, fst(statics(scratch)))
  |> Option.map(~f=Web.Redefinitions.to_string);
};

/* Enter a theorem just as Theorems.Update does, including the variables
   bound by forall. */
let goal_in = ((info, state), ~is_goal) => {
  let (id, _, env, goal) =
    List.find_exn(EvaluatorState.get_theorems(state), ~f=((id, name, _, _)) =>
      is_goal(id, name)
    );
  let rule =
    ProofRule.exp_to_rule(Substitution.in_exp(Environment.empty, goal));
  let ctx = Statics.Map.ctx_of(id, info) |> Option.value_exn;
  let ctx =
    List.fold_left(~f=Ctx.extend, ~init=ctx, List.rev(rule.bindings));
  (
    info,
    SemanticCtx.of_ctx_and_env(ctx, env),
    ProofRule.conclusion_exp(rule),
  );
};
let enter_goal = (whole, source, ~is_goal) => {
  let (info, elab) = statics(whole);
  check(int, source, 0, Id.Map.count(info, ~f=Info.is_error));
  let (_, state) = Evaluator.evaluate(~env=Builtins.env_init, elab);
  goal_in((info, state), ~is_goal);
};

/* A learner can also write a rev_rev. The lemmas may name nothing again. */
let enter = ((prelude, theorem), source) => {
  check(
    option(string),
    source,
    None,
    message(~prelude, AtOnce.exp(source)),
  );
  let (_, whole) =
    Web.TheoremExerciseMode.stitch(
      ~prelude,
      ~lemmas=AtOnce.exp(source),
      ~theorem,
    );
  enter_goal(whole, source, ~is_goal=(id, _) =>
    Id.equal(id, Exp.rep_id(theorem))
  );
};

let step = ((_, sem, goal), kind) =>
  StepperBase.Stepper.calculate(
    ~settings=NewValue(CoreSettings.on),
    ~exp=NewValue(goal),
    ~ctx=NewValue(sem),
    ~ana=NewValue(Typ.fresh_atom(Bool)),
    mk_test_step(~step_kind=kind, ()),
  );

let offers = ((info, sem, _), name, at) => {
  let box =
    Web.AxiomsBox.Update.calculate(
      ~info_map=NewValue(info),
      ~ctx=NewValue(sem),
      ~selected_exp=NewValue(Some(at)),
      Web.AxiomsBox.Model.init,
    );
  Calc.get_saved([], box.filtered_rewrites)
  |> List.exists(~f=(a: Web.AssumptionBox.Model.t) =>
       String.equal(a.ctx_entry.name, name) && !a.ctx_entry.is_captured
     );
};

let rewrite = (proof, name, at) => {
  check(bool, "offered " ++ name, true, offers(proof, name, at));
  let (_, result, _) =
    step(proof, StepKindHelpers.mk_axiom_step(~name, ~equality=name, at));
  Calc.get_value(result);
};

let lhs = e => fst(Test_ProofCtx.sides(e));
let argument = e =>
  switch (DHExp.strip_ascriptions(e).term) {
  | Ap(_, _, a) => a
  | _ => fail("expected an application of rev")
  };

let lemmas = {|
theorem unfold_rev = forall xs : [Int] -> rev(xs) == (case xs | [] => [] | h :: t => snoc(rev(t), h) end) in
theorem rev_nil = rev([]) == [] in ?
|};

let unfold = ((_, _, goal) as proof) => {
  let unfolded = rewrite(proof, "unfold_rev", lhs(goal));
  switch (DHExp.strip_ascriptions(lhs(unfolded)).term) {
  | Match(scrut, _) =>
    check(
      bool,
      "case on rev(xs)",
      true,
      Equality.semantic.exp(scrut, argument(lhs(goal))),
    )
  | _ => fail("unfold_rev did not expose the case")
  };
};

let base_case = ((info, _, _) as proof) => {
  open InductionCaseHelpers;
  let (model, _, _) =
    step(
      proof,
      mk_induction_with_cases(
        ~scrut_str="xs",
        ~cases=[
          mk_case(~pattern_str="[]", ()),
          mk_case(~pattern_str="hd::tl", ()),
        ],
      ),
    );
  switch (model.step_kind) {
  | InductionStep({ cases: [nil, cons], is_exhaustive, _ }) =>
    check(bool, "exhaustive", true, Calc.get_saved(false, is_exhaustive));
    check(
      int,
      "case equation and induction hypothesis",
      2,
      List.length(Calc.get_saved([], cons.hypotheses)),
    );
    let exp = Calc.get_saved_exc(~print="base case", nil.inner_exp);
    let ctx = Calc.get_saved_exc(~print="context", nil.inner_ctx);
    let result = rewrite((info, ctx, exp), "rev_nil", argument(lhs(exp)));
    switch (DHExp.strip_ascriptions(argument(lhs(result))).term) {
    | ListLit(([], _)) => ()
    | _ => fail("rev_nil did not turn rev(rev([])) into rev([])")
    };
  | _ => fail("expected two induction cases")
  };
};

/* Whatever the learner writes, the lemmas cell says that a name is defined again,
   or the goal is what it is after the prelude alone, and a fact about all that
   it names can be cited for it as if it was the only lemma. Both cells are general programs. The goal is
   the prelude's own result, so it reads the names of the prelude. */
let goal_reads_the_prelude = {
  /* The types declared at the top, and whether they have parameters */
  let types = program =>
    Web.EditorUtil.fold_cell(
      ~modules=true,
      ~f=
        (e: Exp.t, _, later) =>
          switch (e.term) {
          | TyAlias({ term: Var(x), _ }, _, _) => [
              (TyVar.written(x), false),
              ...later,
            ]
          | TyAlias(tp, _, _) =>
            (
              TPat.head_name_of(tp)
              |> Option.to_list
              |> List.map(~f=x => (TyVar.written(x), true))
            )
            @ later
          /* No other definition is a type's own. */
          | _ => later
          },
      ~last=_ => [],
      program,
    );
  let gen = {
    open QCheck.Gen;
    let program = size =>
      pair(bool, Programs.percent(10))
      >>= (
        ((shadows, quotations)) =>
          Programs.gen({
            ...Programs.running,
            shadows,
            /* Reading them takes long. */
            quotations,
            size,
          })
      );
    /* Names no prelude has. A digit in a string or a label may change too. */
    let renamed =
      Str.global_replace(
        Str.regexp({|\b\(\(x\|T\|M\|f\|m\)[0-9]+\|[A-Z]\)\b|}),
        {|\1_0|},
      );
    let name = oneof_list(["x0", "x1", "x2", "x3", "f", "length"]);
    let extra = typ =>
      oneof([
        map(Printf.sprintf("type V = %s"), typ),
        map(Printf.sprintf("type V = %s"), typ),
        map(Printf.sprintf("type %s = Bool"), typ),
        map(Printf.sprintf("module %s = { type X = Int }"), typ),
        map(Printf.sprintf("type U = + %s(Bool)"), oneof_list(["A", "M"])),
        map(Printf.sprintf("let %s = 5"), name),
        map(Printf.sprintf("theorem %s = true"), name),
        map(Printf.sprintf("let z = (let %s = 5 in 1)"), name),
        map(Printf.sprintf("module %s = { let n = 1 }"), typ),
        map(Printf.sprintf("use %s"), oneof_list(["Int", "Nat", "Float"])),
      ]);
    let lemmas = typ =>
      triple(
        list_size(int_range(0, 2), extra(typ)),
        oneof_weighted([
          (4, map(renamed, program(1))),
          (1, program(1)),
          (2, pure("()")),
        ]),
        pure(),
      )
      |> map(((extras, program, ())) =>
           String.concat(List.map(extras, ~f=d => d ++ " in\n")) ++ program
         );
    program(2)
    >>= (
      prelude => {
        let declared = List.map(types(Programs.parse(prelude)), ~f=fst);
        map(
          lemmas => (prelude, lemmas),
          lemmas(oneof_list(["Option", ...declared])),
        );
      }
    );
  };
  let last = program =>
    Web.EditorUtil.fold_cell(
      ~modules=true,
      ~f=(_, _, e) => e,
      ~last=Fn.id,
      program,
    );
  let with_last = (program, e) =>
    Web.EditorUtil.fold_cell(
      ~modules=true,
      ~f=(_, put, body) => put(body),
      ~last=_ => e,
      program,
    );
  /* A fact that names all that `e` does, whatever the type of `e` is */
  let theorem = (name, e, body) => {
    let statement: Exp.term =
      BinOp(
        Poly(Equals),
        Exp.fresh(Ap(Forward, AtOnce.exp("fun _ -> 1"), e)),
        AtOnce.exp("1"),
      );
    Exp.fresh(Theorem(Hyp.fresh(Var(name)), Exp.fresh(statement), body));
  };
  let speaks = QuickAndSlow.aim(~minimum=200, "a name is defined again");
  let silent = QuickAndSlow.aim(~minimum=200, "no name is defined again");
  let types_again = QuickAndSlow.aim(~minimum=100, "a type is defined again");
  let citing = QuickAndSlow.aim(~minimum=100, "a fact is cited");
  let again =
    QuickAndSlow.aim(~minimum=20, "the same constructors, declared again");
  QuickAndSlow.law(
    ~quick=2,
    ~count=1000,
    ~aims=[speaks, types_again, silent, citing, again],
    "the goal reads the instructor's definitions",
    QCheck.make(
      ~print=((prelude, lemmas)) => prelude ++ "\nlemmas:\n" ++ lemmas,
      gen,
    ),
    ((prelude, lemmas)) => {
      let program = Programs.parse(prelude);
      /* The goal reads every type of the prelude, and built-in names. */
      let reads =
        [
          "length",
          ...List.map(
               [("Option", true), ...types(program)],
               ~f=((x, has_parameter)) =>
               Printf.sprintf(
                 "fun (x : %s) -> x",
                 has_parameter ? x ++ "(Int)" : x,
               )
             ),
        ]
        |> String.concat(~sep=", ");
      let shown =
        Exp.fresh(
          Tuple([
            Unlabeled(last(program)),
            Unlabeled(AtOnce.exp("(" ++ reads ++ ")")),
          ]),
        );
      let prelude = with_last(program, AtOnce.exp("()"));
      let lemmas = Programs.parse(lemmas);
      let has_type = ((x, _)) =>
        List.Assoc.mem(types(program), x, ~equal=String.equal);
      if (List.exists(types(lemmas), ~f=has_type)) {
        QuickAndSlow.reach(types_again);
      };
      let lemmas =
        with_last(
          lemmas,
          theorem("fact", Exp.replace_all_ids(shown), last(lemmas)),
        );
      switch (message(~prelude, lemmas)) {
      | Some(_) =>
        QuickAndSlow.reach(speaks);
        true;
      | None =>
        let run = lemmas => {
          let (_, whole) =
            Web.TheoremExerciseMode.stitch(
              ~prelude,
              ~lemmas,
              ~theorem=theorem("g", shown, shown),
            );
          let (info, elab) = statics(whole);
          let (value, state) =
            Evaluator.evaluate(~env=Builtins.env_init, elab);
          let (_, _, goal) as proof =
            goal_in((info, state), ~is_goal=(_, name) =>
              String.equal(name, "g")
            );
          (
            info,
            value,
            Test_Evaluator_Prelude.elaborated_type(info, shown),
            offers(proof, "fact", lhs(goal)),
          );
        };
        let (_, value, ty, cited) =
          run(
            theorem("fact", Exp.replace_all_ids(shown), AtOnce.exp("()")),
          );
        let (info, value', ty', cited') = run(lemmas);
        let ctx_at = e =>
          Statics.Map.ctx_of(Exp.rep_id(e), info) |> Option.value_exn;
        let (given, ctx) = (ctx_at(last(prelude)), ctx_at(shown));
        QuickAndSlow.reach(silent);
        if (cited') {
          QuickAndSlow.reach(citing);
        };
        if (List.exists(
              Ctx.added_bindings(ctx, given).entries,
              ~f=
                fun
                | ConstructorEntry({ name, _ }) =>
                  Option.is_some(Ctx.lookup_ctr(given, TyVar.written(name)))
                | VarEntry(_)
                | TVarEntry(_)
                | LivelitEntry(_)
                | TheoremEntry(_) => false,
            )) {
          QuickAndSlow.reach(again);
        };
        let show = (value, ty, cited) =>
          Printf.sprintf(
            "%s : %s, fact cited: %b",
            QCheck_Util.show_core_exp(value),
            Typ.pretty_print(ty),
            cited,
          );
        Equality.semantic.exp(value, value')
        && Typ.equal_up_to_aliases(ctx, ty, ty')
        && Bool.equal(cited, cited')
        || QCheck.Test.fail_reportf(
             "%s\nnot %s",
             show(value', ty', cited'),
             show(value, ty, cited),
           );
      };
    },
  );
};

/* An exercise as a learner works on it: every action goes through the mode,
   the pause after each one included, and evaluation answers at once. */
module Session = {
  module Mode = Web.TheoremExerciseMode;
  let settings = Web.Settings.Model.init;

  let calculate = (~is_edited, model) => {
    Web.CodeWithStatics.StaticsDebounce.force_on_next := is_edited;
    Mode.Update.calculate(
      ~settings=settings.core,
      ~autoprobe_mode=Off,
      ~is_edited,
      ~schedule_action=_ => (),
      model,
    );
  };

  let answered = model => {
    let batch =
      switch (Web.WorkerClient.latest_request^) {
      | Some({ request: { batch, _ }, _ }) => batch
      | None => []
      };
    Web.WorkerClient.cancel();
    switch (List.Assoc.find(batch, "theorem", ~equal=String.equal)) {
    | None => model
    | Some(asked) =>
      let result: ProgramResult.t(ProgramResult.inner) =
        switch (WorkerServer.evaluate_sync(asked)) {
        | Ok((result, state)) =>
          ResultOk({
            result,
            state,
          })
        | Error(e) => ResultFail(e)
        };
      Mode.Update.update(
        ~settings,
        Theorem(ResultAction(UpdateResult(result))),
        model,
      ).
        model
      |> calculate(~is_edited=false);
    };
  };

  let act = (model, action) => {
    let updated = Mode.Update.update(~settings, action, model);
    updated.model |> calculate(~is_edited=updated.is_edit) |> answered;
  };

  let edit = (model, action) =>
    act(model, Mode.Update.Lemmas(MainEditor(Perform(action))));

  let zipper = code =>
    Option.value_exn(Haz3lcore.Parser.to_zipper(~root=Exp, code));
  let goal = "theorem goal = forall n : Int -> same(n) == n in ";
  let spec = {
    ...Web.TheoremExercise.blank_spec(~title="same", ~module_name="Same"),
    prelude: zipper("let same = fun x : Int -> x in ?"),
    theorem: zipper(goal ++ "()"),
  };

  let steps = (model: Mode.Model.t) =>
    model.cells.theorem.result.theorems
    |> Web.Theorems.Model.persist
    |> Web.Theorems.Model.sexp_of_persistent
    |> Sexplib.Sexp.to_string;

  let score = (model: Mode.Model.t) =>
    Web.Theorems.Model.get_score(model.cells.theorem.result.theorems);

  /* A proof of a step of evaluation and one that cites a lemma. The caret is
     in the lemmas, after the name of a finished definition. */
  let proof = (~exercise=spec, ~statement=spec.theorem, ~target=?, name) => {
    let last = " = 1 in ?";
    let lemmas =
      "theorem assumed = forall x : Int -> forall y : Int -> (x == y) == true in let "
      ++ name
      ++ last;
    let base = Mode.Model.of_spec(exercise);
    let model =
      {
        ...base,
        cells: {
          ...base.cells,
          lemmas: Test_LineNumbers.cell(lemmas),
          theorem:
            Web.CellEditor.Model.mk(
              Haz3lcore.Editor.Model.mk(~root=Exp, statement),
            ),
        },
      }
      |> calculate(~is_edited=true)
      |> answered;
    let model =
      Fn.apply_n_times(
        ~n=String.length(last),
        edit(_, Move(Local(Left, ByChar))),
        model,
      );
    let id = Option.value(target, ~default=Exp.rep_id(term(statement)));
    let step = (model: Mode.Model.t, action) => {
      let theorems = model.cells.theorem.result.theorems;
      let (n, _) =
        Calc.get_saved([], theorems.thms)
        |> List.findi_exn(~f=(_, x) => Id.equal(x, id));
      act(
        model,
        Theorem(ResultAction(TheoremsAction(TheoremUpdate(n, action)))),
      );
    };
    let model = step(model, StepForward(0));
    let thm =
      Id.Map.find(model.cells.theorem.result.theorems.thm_map, id)
      |> Option.value_exn;
    let goal =
      switch (thm.stepper_view.root.next_step) {
      | Some({ expr: Calculated(goal), _ }) => goal
      | Some({ expr: Pending, _ })
      | None => fail("no step was taken")
      };
    step(
      model,
      NextStep(AddAxiomStep("assumed", 0, goal, Right, "assumed")),
    );
  };

  let proved = (label, model) =>
    check(
      option(pair(float(0.), float(0.))),
      label,
      Some((1., 2.)),
      score(model),
    );

  let reopen = (exercise, saved) =>
    Mode.Model.unpersist(exercise, saved)
    |> calculate(~is_edited=true)
    |> answered;

  /* Keep the proved tile intact when the assignment drops a different theorem. */
  let shifted_goal = () => {
    let pieces = Haz3lcore.Zipper.unselect_and_zip(~erase_buffer=true);
    let prefix =
      zipper("theorem earlier = true in ?") |> pieces |> List.drop_last_exn;
    let statement = Haz3lcore.Zipper.unzip(prefix @ pieces(spec.theorem));
    let exercise = {
      ...spec,
      theorem: statement,
    };
    let model =
      proof(
        ~exercise,
        ~statement,
        ~target=Exp.rep_id(term(spec.theorem)),
        "sam",
      );
    check(
      option(pair(float(0.), float(0.))),
      "both declarations present",
      Some((2., 3.)),
      score(model),
    );
    let saved = Mode.Model.persist(model);
    check(
      bool,
      "untouched assignment",
      true,
      Option.is_none(saved.statement),
    );
    proved("after removing the earlier theorem", reopen(spec, saved));
  };

  /* The score alone would miss a proof moving to the other occurrence. */
  let repeated_goal = () => {
    let exercise = () => {
      ...spec,
      theorem: zipper(goal ++ goal ++ "()"),
    };
    let check_first = (label, model: Mode.Model.t) => {
      let id = Exp.rep_id(term(model.spec.theorem));
      let first =
        Id.Map.find_exn(model.cells.theorem.result.theorems.thm_map, id);
      check(
        option(bool),
        label,
        Some(true),
        Web.StepperView.Model.get_validity(first.stepper_view),
      );
      check(
        option(pair(float(0.), float(0.))),
        label,
        Some((1., 3.)),
        score(model),
      );
    };
    let start = exercise();
    let model = proof(~exercise=start, ~statement=start.theorem, "sam");
    check_first("only the first goal is proved", model);
    check_first(
      "only the first goal is proved after a fresh parse",
      reopen(exercise(), Mode.Model.persist(model)),
    );
  };

  /* A pasted copy and a correction matching a local statement both get new tile IDs. */
  let same_goal = corrected => {
    let text = Haz3lcore.PersistentZipper.to_string(spec.theorem);
    let exercise =
      corrected
        ? {
          ...spec,
          theorem: zipper("theorem goal = forall n : Int -> n == n in ()"),
        }
        : spec;
    let statement =
      Test_Editing.perform(exercise.theorem, [Select(All), Paste(text)]);
    check(
      string,
      "same statement",
      text,
      Haz3lcore.PersistentZipper.to_string(statement),
    );
    check(
      bool,
      "new goal id",
      false,
      Id.equal(
        Exp.rep_id(term(statement)),
        Exp.rep_id(term(spec.theorem)),
      ),
    );
    let model = proof(~exercise, ~statement, "sam");
    proved("after paste", model);
    let again = reopen(spec, Mode.Model.persist(model));
    proved("after reload", again);
    proved("after a second save", reopen(spec, Mode.Model.persist(again)));
  };

  /* Student export carries the proof but omits the instructor's edits. */
  let exported_proof = (~fold=false) =>
    TestStore.with_clean_store(() => {
      open Web;
      let id = Exercise.id_of(Test_SaveLeft.spec_of(`Theorem));
      let exercise = {
        ...spec,
        id,
      };
      let model = proof(~exercise, "sam");
      let model =
        if (fold) {
          let instructor = {
            ...settings,
            instructor_mode: true,
          };
          let edit_theorem = (model, action) => {
            let updated =
              Mode.Update.update(
                ~settings=instructor,
                Theorem(MainEditor(Perform(action))),
                model,
              );
            updated.model |> calculate(~is_edited=updated.is_edit) |> answered;
          };
          let model =
            Fn.apply_n_times(
              ~n=String.length(" in ()"),
              edit_theorem(_, Move(Local(Left, ByChar))),
              model,
            )
            |> edit_theorem(_, Project(SetIndicated(Specific(Fold))));
          let stmt = model.cells.theorem.editor.editor.state.zipper;
          check(
            bool,
            "goal has fold",
            true,
            String.is_substring(
              Haz3lcore.PersistentZipper.to_string(stmt),
              ~substring="^^fold(n)",
            ),
          );
          check(
            bool,
            "same goal id",
            true,
            Id.equal(
              Exp.rep_id(term(stmt)),
              Exp.rep_id(term(spec.theorem)),
            ),
          );
          model;
        } else {
          model;
        };
      proved("before export", model);
      ExercisesMode.Store.save_exercise(
        Theorem({
          ...model,
          title: "local title",
        }),
      );
      let file =
        ExercisesMode.Store.export(
          ~settings=settings.core,
          ~instructor_mode=false,
        )
        |> ExercisesMode.Store.read_export;
      let raw = List.Assoc.find_exn(file.exercise_data, id, ~equal=Id.equal);
      switch (ExercisesMode.Store.decode_exercise(raw)) {
      | Some(PTheorem(saved)) =>
        check(option(string), "no local title", None, saved.title);
        proved("student export", reopen(exercise, saved));
      | None
      | Some(PCode(_) | PDerivation(_)) => fail("expected theorem")
      };
    });

  let refused = model => Option.is_some(Mode.Model.redefinitions(model));

  /* A reply queued before a redefinition cannot advance the hidden goal. */
  let reply_to_hidden_goal = () => {
    Web.WorkerClient.cancel();
    let open_goal = Mode.Model.of_spec(spec) |> calculate(~is_edited=true);
    let id = Option.value_exn(open_goal.cells.theorem.result.asked);
    let hidden =
      {
        ...open_goal,
        cells: {
          ...open_goal.cells,
          lemmas: Test_LineNumbers.cell("let same = 0 in ?"),
        },
      }
      |> calculate(~is_edited=true);
    check(bool, "goal hidden", true, refused(hidden));
    let batch_keys =
      Option.value_map(
        Web.WorkerClient.latest_request^,
        ~default=[],
        ~f=(latest: Web.WorkerClient.latest) =>
        List.map(latest.request.batch, ~f=fst)
      );
    check(
      bool,
      "hidden goal excluded from worker batch",
      false,
      List.mem(batch_keys, "theorem", ~equal=String.equal),
    );
    check(
      bool,
      "unchanged visible prelude stays in worker batch",
      true,
      List.mem(batch_keys, "prelude", ~equal=String.equal),
    );
    let delivered =
      Mode.Update.update(
        ~settings,
        Theorem(ResultAction(Answer(id, StartStreamingEval))),
        hidden,
      ).
        model;
    let resumed =
      {
        ...delivered,
        cells: {
          ...delivered.cells,
          lemmas: open_goal.cells.lemmas,
        },
      }
      |> calculate(~is_edited=true);
    Web.WorkerClient.cancel();
    check(
      bool,
      "visible goal asks again",
      true,
      Option.exists(resumed.cells.theorem.result.asked, ~f=next => next != id),
    );
    check(
      bool,
      "hidden goal unchanged",
      true,
      phys_equal(hidden.cells.theorem.result, delivered.cells.theorem.result),
    );
  };

  let reload = model =>
    Mode.Model.persist(model)
    |> Mode.Model.sexp_of_persistent
    |> Mode.Model.persistent_of_sexp
    |> Mode.Model.unpersist(spec);

  /* `name` gets the letters of `typed`, one after the other. `refuses` is the
     one that makes it a name of the exercise. */
  let keeps_the_proof = (~name, ~typed, ~refuses=?, ~reloads=false, ()) => {
    let model = proof(name);
    let before = steps(model);
    let same = (what, later) =>
      check(string, "steps, " ++ what, before, steps(later));
    check(
      option(pair(float(0.), float(0.))),
      "proved",
      Some((1., 2.)),
      score(model),
    );
    let last =
      String.to_list(typed)
      |> List.foldi(
           ~init=model,
           ~f=(i, model, c) => {
             let model = edit(model, Insert(String.of_char(c)));
             let what = "letter " ++ Int.to_string(i + 1);
             check(
               bool,
               what ++ " refused",
               Option.mem(refuses, i, ~equal=Int.equal),
               refused(model),
             );
             same(what, model);
             if (reloads && refused(model)) {
               /* Nothing is known of the program at first. */
               let model =
                 reload(model)
                 |> calculate(~is_edited=false)
                 |> answered
                 |> calculate(~is_edited=true)
                 |> answered;
               check(bool, "refused after a reload", true, refused(model));
               same("after a reload", model);
               model;
             } else {
               model;
             };
           },
         );
    check(bool, "silent at the end", false, refused(last));
    check(
      option(pair(float(0.), float(0.))),
      "score at the end",
      score(model),
      score(last),
    );
  };
};

let tests = (
  "TheoremExercise",
  goal_reads_the_prelude
  @ [
    test_case(
      "Reverse! Reverse! uses unfold_rev and rev_nil",
      `Quick,
      () => {
        let proof = enter(reverse_reverse(), lemmas);
        unfold(proof);
        base_case(proof);
      },
    ),
    test_case(
      "a fact is cited with the types it was applied to",
      `Quick,
      () => {
        let at_goal = source =>
          enter_goal(AtOnce.exp(source), source, ~is_goal=(_, name) =>
            String.equal(name, "g")
          );
        List.iter(
          [
            {|(typfun a ->
  theorem t = (None@<a> == None@<a>) == true in
  theorem g = (None@<Int> == None@<Int>) == true in
  ())@<Int>|},
            /* Two calls, each with its own t. */
            {|let f = typfun a ->
  theorem t = (None@<a> == None@<a>) == true in
  fun (u : Bool) ->
    if u then (theorem g = (None@<Int> == None@<Int>) == true in ()) else () in
let h = f@<Int> in
let k = f@<Bool> in
k(false); h(true)|},
          ],
          ~f=source => {
            let (_, _, goal) as proof = at_goal(source);
            check(
              string,
              source,
              "true == true",
              rewrite(proof, "t", lhs(goal)) |> QCheck_Util.show_core_exp,
            );
          },
        );
        let (_, _, goal) as proof =
          at_goal(
            {|(typfun a ->
  theorem t = forall (x : a) -> x == (fun (z : a) -> z)(x) in
  theorem g = true == false in
  ())@<Int>|},
          );
        check(
          bool,
          "a rule for Int is not offered for a Bool",
          false,
          offers(proof, "t", lhs(goal)),
        );
      },
    ),
    test_case(
      "a lemma about a member of a module is offered and rewrites the goal",
      `Quick,
      () =>
      List.iter(
        [
          (
            "module M = { let n = 1 } in theorem h = M.n == 1 in theorem g = M.n == 1 in ()",
            "1 == 1",
          ),
          (
            "module M = { let n(x : Int) = x } in theorem h = forall x : Int -> M.n(x) == x in theorem g = forall x : Int -> M.n(x) == x in ()",
            "x == x",
          ),
        ],
        ~f=((source, expected)) => {
          let (_, _, goal) as proof =
            enter_goal(AtOnce.exp(source), source, ~is_goal=(_, name) =>
              String.equal(name, "g")
            );
          check(
            string,
            source,
            expected,
            rewrite(proof, "h", lhs(goal)) |> QCheck_Util.show_core_exp,
          );
        },
      )
    ),
    test_case(
      "a name that means something else is refused",
      `Quick,
      () => {
        let ours = xs =>
          Some(
            "This exercise already defines " ++ xs ++ " Choose another name.",
          );
        let use =
          Some(
            "This `use` changes what the goal means. Put it inside a definition.",
          );
        let rev = {|let rev = fun x : Int -> x in |};
        List.iter(
          [
            (rev, "let rev = 0 in ?", ours("`rev`.")),
            (rev, "let (n, rev) = (1, false) in ?", ours("`rev`.")),
            (rev, "let rev(xs) = [] in ?", ours("`rev`.")),
            (rev, "module rev = { let n = 1 } in ?", ours("`rev`.")),
            (
              rev ++ "let n = 1 in ",
              "let n = 0 in let rev = n in ?",
              Some(
                "This exercise already defines `n`, `rev`. Choose other names.",
              ),
            ),
            (rev, "theorem rev = true in ?", None),
            (rev, "let f(rev) = rev in ?", None),
            (rev, "let n = (let rev = 2 in rev) in ?", None),
            ("let length = 0 in ", "let length = 1 in ?", ours("`length`.")),
            (
              "",
              "let length = 1 in ?",
              Some("`length` is already defined. Choose another name."),
            ),
            (
              "",
              "type Option = Int in let length = 1 in ?",
              Some(
                "`Option`, `length` are already defined. Choose other names.",
              ),
            ),
            ("type T = + A(Int) in ", "type T = Int in ?", ours("`T`.")),
            (
              "type T = + A(Int) in ",
              "module T = { type X = Int } in ?",
              None,
            ),
            ("type T = + A(Int) in ", "module T = { let n = 1 } in ?", None),
            ("type T = + A(Int) in ", "type V = T in ?", None),
            (
              "type T = + A(Int) in ",
              "type V = + A(Bool) in type W = T in ?",
              None,
            ),
            (
              "type T = + A(Int) in ",
              "module A = {} in type W = T in ?",
              None,
            ),
            (
              "module A = { type X = Int } in type T = + A(Int) in ",
              "module A = { type X = Bool } in type W = T in ?",
              ours("`A`."),
            ),
            (
              "type T = + A(Int) in ",
              "type W = T in type V = + A(Bool) in ?",
              ours("`A`."),
            ),
            ("type T = + A(Int) in ", "type V = + OtherCase in ?", None),
            ("type T = + A + OtherCase(T) in ", "type V = T in ?", None),
            ("type T(a) = + A(a) in ", "type V(b) = T(b) in ?", None),
            (
              "type T = + A(Int) in ",
              "type V = + A(Bool) in ?",
              ours("`A`."),
            ),
            (
              "type T = + A(Int) in type U = + A(Bool) in ",
              "type V = T in ?",
              ours("`A`."),
            ),
            (
              "type T = + A in ",
              "module A = { let n = 0 } in ?",
              ours("`A`."),
            ),
            (
              "type T = + A in module A = { let n = 0 } in ",
              "type V = T in ?",
              ours("`A`."),
            ),
            ("", "use Nat in ?", use),
            ("use Nat in ", "use Int in use Nat in ?", None),
            ("use Nat in ", "let n = (use Int in 1) in ?", None),
            ("use Nat in ", "use Int in ?", use),
          ],
          ~f=((prelude, lemmas, expected)) =>
          check(
            option(string),
            prelude ++ lemmas,
            expected,
            message(
              ~prelude=AtOnce.exp(prelude ++ "?"),
              AtOnce.exp(lemmas),
            ),
          )
        );
      },
    ),
    test_case(
      "a lemma about a module is cited after an alias of a type",
      `Quick,
      () => {
        let exercise = (
          AtOnce.exp("type T = Int in module M = { let n = 1 } in ?"),
          AtOnce.exp("theorem g = M.n == 1 in ()"),
        );
        let (_, _, goal) as proof =
          enter(exercise, "theorem h = M.n == 1 in type U = T in ?");
        ignore(rewrite(proof, "h", lhs(goal)));
      },
    ),
    test_case(
      "no exercise starts with lemmas that are refused",
      `Quick,
      () => {
        check(bool, "exercises", false, List.is_empty(theorem_exercises));
        List.iter(theorem_exercises, ~f=spec =>
          check(
            option(string),
            spec.title,
            None,
            message(~prelude=term(spec.prelude), term(spec.lemmas)),
          )
        );
      },
    ),
    test_case(
      "a refused name is reported at the lemmas and by the grader, and nothing is proved",
      `Quick,
      () => {
        let spec = Session.spec;
        let model = lemmas => {
          let base = Web.TheoremExerciseMode.Model.of_spec(spec);
          let cell = Test_LineNumbers.cell(lemmas);
          let (scratch, whole) =
            Web.TheoremExerciseMode.stitch(
              ~prelude=term(spec.prelude),
              ~lemmas=term(cell.editor.editor.state.zipper),
              ~theorem=term(spec.theorem),
            );
          let calculate = (cell, term) =>
            Web.CellEditor.Update.calculate(
              ~settings=Web.Settings.Model.init.core,
              ~is_edited=true,
              ~stitch=_ => term,
              ~queue_worker=None,
              cell,
            );
          {
            ...base,
            cells: {
              prelude: calculate(base.cells.prelude, term(spec.prelude)),
              lemmas: calculate(cell, scratch),
              theorem: calculate(base.cells.theorem, whole),
            },
          };
        };
        let shown = model =>
          Web.TheoremExerciseMode.View.view(
            ~globals=Test_LineNumbers.globals(~line_numbers=false),
            ~take_focus=_ => Ui_effect.Ignore,
            ~inject=_ => Ui_effect.Ignore,
            ~inject_explainthis=_ => Ui_effect.Ignore,
            ~selection=None,
            model,
          )
          |> Test_LineNumbers.html;
        let summary = model =>
          Web.GradeExercise.grade_theorem(
            spec,
            Web.TheoremExerciseMode.Model.persist(model),
          ).
            summary;
        let text = "This exercise already defines `same`. Choose another name.";
        List.iter(
          [("let same = 0 in ?", true), ("let mine = 0 in ?", false)],
          ~f=((lemmas, refused)) => {
            let model = model(lemmas);
            let page = shown(model);
            check(
              list(string),
              "names in the line, " ++ lemmas,
              refused ? ["same"] : [],
              Test_LineNumbers.select(".cell-error .substituted-var", page)
              |> List.map(~f=Test_LineNumbers.H.inner_text),
            );
            check(
              bool,
              "proof, " ++ lemmas,
              !refused,
              Test_LineNumbers.renders(".theorems", page),
            );
            let local = {
              ...model,
              cells: {
                ...model.cells,
                prelude: Test_LineNumbers.cell("let mine = 1 in ?"),
              },
            };
            check(
              bool,
              "grader uses the assigned Prelude, " ++ lemmas,
              refused,
              String.is_substring(summary(local), ~substring=text),
            );
          },
        );
      },
    ),
    test_case(
      "each proof is asked for once",
      `Quick,
      () => {
        /* A theorem inside a definition, #3854 */
        let prelude =
          AtOnce.exp(
            "let a = theorem t = true in theorem u = true in 1 in ?",
          );
        let theorem = AtOnce.exp("theorem g = a == 1 in ()");
        let (_, whole) =
          Web.TheoremExerciseMode.stitch(
            ~prelude,
            ~lemmas=AtOnce.exp("let a = 2 in ?"),
            ~theorem,
          );
        let (_, state) =
          Evaluator.evaluate(~env=Builtins.env_init, snd(statics(whole)));
        check(
          list(string),
          "theorems",
          ["g", "t", "u"],
          EvaluatorState.get_theorems(state)
          |> List.map(~f=((_, name, _, _)) => name)
          |> List.sort(~compare=String.compare),
        );
      },
    ),
    test_case(
      "a proof survives removal of an earlier theorem",
      `Quick,
      Session.shifted_goal,
    ),
    test_case(
      "identical theorem declarations keep separate proofs",
      `Quick,
      Session.repeated_goal,
    ),
    test_case("proof after pasting the same goal", `Slow, () =>
      Session.same_goal(false)
    ),
    test_case("proof after a correction matches the local goal", `Slow, () =>
      Session.same_goal(true)
    ),
    test_case(
      "student export replays the proof",
      `Slow,
      Session.exported_proof(~fold=false),
    ),
    test_case(
      "student export replays the proof of a folded goal",
      `Slow,
      Session.exported_proof(~fold=true),
    ),
    test_case(
      "a hidden goal ignores a queued reply",
      `Quick,
      Session.reply_to_hidden_goal,
    ),
    test_case("a proof stays while a name is refused", `Quick, () =>
      Session.keeps_the_proof(~name="sam", ~typed="es", ~refuses=0, ())
    ),
    test_case(
      "a proof stays when the page is loaded while a name is refused",
      `Quick,
      () =>
      Session.keeps_the_proof(
        ~name="sam",
        ~typed="es",
        ~refuses=0,
        ~reloads=true,
        (),
      )
    ),
    test_case("a proof stays while a lemma is renamed", `Quick, () =>
      Session.keeps_the_proof(~name="hal", ~typed="fs", ())
    ),
  ],
);
