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
                  Option.is_some(Ctx.lookup_ctr(given, name))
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

/* Reverse! Reverse! as a learner works on it: every action goes through the
   mode, the pause after each one included, and evaluation answers at once. */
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

  let answered = model =>
    switch (Web.WorkerClient.latest_request^) {
    | None => model
    | Some({ request: { batch, _ }, _ }) =>
      Web.WorkerClient.cancel();
      List.fold_left(
        batch,
        ~init=model,
        ~f=(model, (key, value)) => {
          let result: ProgramResult.t(ProgramResult.inner) =
            switch (WorkerServer.evaluate_sync(value)) {
            | Ok((result, state)) =>
              ResultOk({
                result,
                state,
              })
            | Error(e) => ResultFail(e)
            };
          let answer =
            Web.CellEditor.Update.ResultAction(UpdateResult(result));
          switch (key) {
          | "theorem" =>
            Mode.Update.update(~settings, Theorem(answer), model).model
          | _ => model
          };
        },
      )
      |> calculate(~is_edited=false);
    };

  let act = (model, action) =>
    Mode.Update.update(~settings, action, model).model
    |> calculate(~is_edited=true)
    |> answered;

  let edit = (model, action) =>
    act(model, Mode.Update.Lemmas(MainEditor(Perform(action))));

  let spec = () =>
    List.find_exn(theorem_exercises, ~f=spec =>
      String.equal(spec.module_name, "Ex_ReverseReverse")
    );

  let steps = (model: Mode.Model.t) =>
    model.cells.theorem.result.theorems
    |> Web.Theorems.Model.persist
    |> Web.Theorems.Model.sexp_of_persistent
    |> Sexplib.Sexp.to_string_hum;

  let score = (model: Mode.Model.t) =>
    Web.Theorems.Model.get_score(model.cells.theorem.result.theorems);

  /* A proof of a step of evaluation and one that cites a lemma. The caret is
     in the lemmas, after the name of a finished definition. */
  let proof = name => {
    let last = " = 1 in ?";
    let lemmas =
      "theorem assumed = forall xs : [Int] -> forall ys : [Int] -> (xs == ys) == true in let "
      ++ name
      ++ last;
    let base = Mode.Model.of_spec(spec());
    let model =
      {
        ...base,
        cells: {
          ...base.cells,
          lemmas: Test_LineNumbers.cell(lemmas),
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
    let id = Exp.rep_id(term(spec().theorem));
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
    let model =
      step(
        model,
        NextStep(AddAxiomStep("assumed", 0, goal, Right, "assumed")),
      );
    model;
  };

  let refused = model => Option.is_some(Mode.Model.redefinitions(model));

  let reload = model =>
    Mode.Model.persist(model)
    |> Mode.Model.sexp_of_persistent
    |> Mode.Model.persistent_of_sexp
    |> Mode.Model.unpersist(~settings=settings.core, spec());

  /* `name` gets the letters of `typed`, one after the other. */
  let keeps_the_proof = (~name, ~typed, ~refuses, ~reloads) => {
    let model = proof(name);
    let same = (what, later) => {
      check(string, "steps, " ++ what, steps(model), steps(later));
    };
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
             check(bool, what ++ " refused", i == refuses, refused(model));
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

module Trial = {
  open Web;
  let buf = Buffer.create(100);
  let queue: ref(list(Page.Update.t)) = ref([]);
  let schedule_action = a => queue := queue^ @ [a];
  let calc = (~dynamics=true, ~is_edited, m) =>
    History.Update.calculate(~schedule_action, ~is_edited, ~dynamics, m);
  let raw = (m, a) => {
    let u =
      History.Update.update(
        ~import_log=_ => (),
        ~get_log_and=_ => (),
        ~schedule_action,
        a,
        m,
      );
    calc(~is_edited=u.is_edit, u.model);
  };
  let theorem = a => Page.Update.Editors(Exercises(TheoremExercise(a)));
  let rec drain = m =>
    switch (queue^) {
    | [] => m
    | [a, ...rest] =>
      queue := rest;
      drain(raw(m, a));
    };
  let answer = m =>
    switch (WorkerClient.latest_request^) {
    | None => drain(m)
    | Some({ request: { batch, _ }, callbacks, _ }) =>
      WorkerClient.cancel();
      callbacks.on_result(
        List.map(batch, ~f=((k, v)) => (k, WorkerServer.evaluate_sync(v))),
      );
      drain(m);
    };
  let refresh = m => raw(m, theorem(RefreshStatics));
  let act = (m, a) => raw(m, a) |> answer |> refresh |> answer;
  let mode = (m: History.Model.t): TheoremExerciseMode.Model.t =>
    switch (m.current.editors) {
    | Exercises(e) =>
      List.find_map(
        e.exercises,
        ~f=
          fun
          | Theorem(t) when String.equal(t.module_name, "Ex_ReverseReverse") =>
            Some(t)
          | _ => None,
      )
      |> Option.value_exn
    | _ => failwith("mode")
    };
  let type_ = s => theorem(Lemmas(MainEditor(Perform(Insert(s)))));
  let exercise = e => Page.Update.Editors(Exercises(e));
  let page = (exercises): History.Model.t => {
    let globals = Globals.Model.init();
    let editors: Editors.Model.t = Exercises(exercises);
    {
      current: {
        globals,
        editors,
        explain_this: ExplainThisModel.init,
        selection: Editors.Selection.default_selection(editors),
      },
      undo_stack: [],
      redo_stack: [],
    };
  };
  let run = () => {
    let proved = Session.proof("re");
    let core = Settings.Model.init.core;
    let others =
      List.map(
        ExerciseSettings_base.exercises,
        ~f=
          ExercisesMode.Model.exercise_of_spec(
            ~settings=core,
            ~instructor_mode=false,
          ),
      );
    let at = ref(0);
    let exercises =
      List.mapi(others, ~f=(i, e) =>
        switch (e) {
        | Theorem(t) when String.equal(t.module_name, "Ex_ReverseReverse") =>
          at := i;
          ExercisesMode.Model.Theorem(proved);
        | e => e
        }
      );
    let start =
      page({
        current: at^,
        exercises,
      })
      |> calc(~is_edited=true)
      |> refresh
      |> answer;
    let want = Session.steps(proved);
    let n = ref(0);
    let out = (what, m) => {
      incr(n);
      if (n^ mod 9 == 0) {
        Buffer.add_string(buf, "\n");
      };
      Printf.bprintf(
        buf,
        "%s: %b %s %s | ",
        what,
        Session.refused(mode(m)),
        String.equal(want, Session.steps(mode(m))) ? "same" : "LOST",
        Session.score(mode(m))
        |> Option.value_map(~default="none", ~f=((a, b)) =>
             Printf.sprintf("%.0f/%.0f", a, b)
           ),
      );
    };
    out("start", start);
    let refused = act(start, type_("v"));
    out("refused", refused);
    out("renamed", act(refused, type_("x")));
    let undone = act(refused, Globals(Undo));
    out("undone", undone);
    let redone = act(undone, Globals(Redo));
    out("redone", redone);
    out("redone, renamed", act(redone, type_("x")));
    let u2 = act(act(redone, type_("x")), Globals(Undo));
    out("renamed, undone", u2);
    out("renamed, undone twice", act(u2, Globals(Undo)));
    List.iter(
      [
        ("dynamics", Settings.Update.Dynamics),
        ("statics", Statics),
        ("elaborate", Elaborate),
        ("probe all", ProbeAll),
        ("autoprobe all", SetAutoprobe(All)),
        ("autoprobe caret", SetAutoprobe(Caret)),
        ("instructor", InstructorMode),
        ("fn bodies", Evaluation(ShowFnBodies)),
        ("enable proof", Evaluation(EnableProof)),
        ("implicit", ShowImplicitQuantifiers),
      ],
      ~f=((name, s)) => {
        let set = Page.Update.Globals(Set(s));
        let on = act(refused, set);
        out("set " ++ name, on);
        out("set " ++ name ++ ", renamed", act(on, type_("x")));
        let back = act(on, set);
        out("set " ++ name ++ " twice", back);
        out("set " ++ name ++ " twice, renamed", act(back, type_("x")));
        out(
          "set " ++ name ++ " first",
          act(act(act(start, set), type_("v")), type_("x")),
        );
      },
    );
    let away = act(refused, exercise(SwitchExercise(at^ == 0 ? 1 : 0)));
    out("away", away);
    let back = act(away, exercise(SwitchExercise(at^)));
    out("back", back);
    out("back, renamed", act(back, type_("x")));
    /* away before the pause and the answer */
    let away =
      act(
        raw(start, type_("v")),
        exercise(SwitchExercise(at^ == 0 ? 1 : 0)),
      );
    let back = act(away, exercise(SwitchExercise(at^)));
    out("away at once, back", back);
    out("away at once, back, renamed", act(back, type_("x")));
    let saved = m =>
      ExercisesMode.Model.persist_exercise(Theorem(mode(m)))
      |> ExercisesMode.Model.sexp_of_persistent_exercise
      |> Sexplib.Sexp.to_string
      |> Sexplib.Sexp.of_string
      |> ExercisesMode.Model.persistent_exercise_of_sexp;
    let load = saved => {
      let spec = List.nth_exn(ExerciseSettings_base.exercises, at^);
      ExercisesMode.Model.unpersist_exercise(
        ~settings=core,
        ~instructor_mode=false,
        spec,
        saved,
      );
    };
    let opened = e =>
      page({
        current: at^,
        exercises: List.mapi(exercises, ~f=(i, o) => i == at^ ? e : o),
      });
    let loaded =
      opened(load(saved(refused)))
      |> calc(~dynamics=false, ~is_edited=true);
    out("loaded, first frame", loaded);
    let early = calc(~is_edited=false, loaded) |> answer;
    out("loaded, before the pause", early);
    let loaded = early |> refresh |> answer;
    out("loaded", loaded);
    out("loaded, renamed", act(loaded, type_("x")));
    let again =
      ExercisesMode.Model.persist_exercise(load(saved(loaded)))
      |> load
      |> opened
      |> calc(~is_edited=true)
      |> refresh
      |> answer;
    out("exported and imported", again);
    out("exported and imported, renamed", act(again, type_("x")));
    out(
      "loaded and renamed at once",
      act(
        raw(
          opened(load(saved(refused)))
          |> calc(~dynamics=false, ~is_edited=true),
          type_("x"),
        ),
        type_("y"),
      ),
    );
    /* the answer for the last accepted lemmas comes while they are refused */
    let asked = raw(start, type_("w")) |> refresh;
    let late =
      raw(
        asked,
        theorem(
          Lemmas(MainEditor(Perform(Destruct(Local(Left, ByChar))))),
        ),
      );
    let late = raw(late, type_("v")) |> refresh |> answer;
    out("late answer", late);
    out("late answer, renamed", act(late, type_("x")));
    Buffer.contents(buf);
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
              ours("`T`."),
            ),
            ("type T = + A(Int) in ", "module T = { let n = 1 } in ?", None),
            ("type T = + A(Int) in ", "type V = T in ?", None),
            ("type T = + A(Int) in ", "type V = + B in ?", None),
            ("type T = + A + B(T) in ", "type V = T in ?", None),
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
        let spec: Web.TheoremExercise.spec =
          List.find_exn(theorem_exercises, ~f=spec =>
            String.equal(spec.module_name, "Ex_ReverseReverse")
          );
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
        let text = "This exercise already defines `rev`. Choose another name.";
        List.iter(
          [("let rev = 0 in ?", true), ("let mine = 0 in ?", false)],
          ~f=((lemmas, refused)) => {
            let model = model(lemmas);
            let shows = selector =>
              Test_LineNumbers.renders(selector, shown(model));
            let texts = selector =>
              Test_LineNumbers.select(selector, shown(model))
              |> List.map(~f=Test_LineNumbers.H.inner_text);
            check(
              list(string),
              "names in the line, " ++ lemmas,
              refused ? ["rev"] : [],
              texts(".cell-error .substituted-var"),
            );
            check(bool, "proof, " ++ lemmas, !refused, shows(".theorems"));
            check(
              bool,
              "grader, " ++ lemmas,
              refused,
              String.is_substring(summary(model), ~substring=text),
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
    test_case("a proof stays while a name is refused", `Quick, () =>
      Session.keeps_the_proof(
        ~name="re",
        ~typed="vx",
        ~refuses=0,
        ~reloads=false,
      )
    ),
    test_case(
      "a proof stays when the page is loaded while a name is refused",
      `Quick,
      () =>
      Session.keeps_the_proof(
        ~name="re",
        ~typed="vx",
        ~refuses=0,
        ~reloads=true,
      )
    ),
    test_case("a proof stays while a lemma is renamed", `Quick, () =>
      Session.keeps_the_proof(
        ~name="zz",
        ~typed="zx",
        ~refuses=-1,
        ~reloads=false,
      )
    ),
    test_case("TRIAL", `Quick, () => {
      fail(
        try(Trial.run()) {
        | e => Buffer.contents(Trial.buf) ++ Exn.to_string(e)
        },
      )
    }),
  ],
);
