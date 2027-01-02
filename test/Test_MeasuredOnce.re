open Haz3lcore;
open Web;
open Test_EditSequence;

let edited = (m: History.Model.t) =>
  Page.Update.get_editor(m.current).editor.syntax;

let steps = QuickAndSlow.aim(~minimum=100, "edited segments");
let aim = QuickAndSlow.aim(~minimum=1);
let opened = aim("printed invocations");
let copied = aim("copy");
let cut = aim("cut");
let pasted = aim("text pastes");
let clipboard = aim("clipboard pastes");
let undone = aim("undo");
let redone = aim("redo");
let projected = aim("projector actions");
let probed = aim("probe actions");

let count_action =
  fun
  | Edit(Copy) => QuickAndSlow.reach(copied)
  | Edit(Cut) => QuickAndSlow.reach(cut)
  | Edit(Paste(_)) => QuickAndSlow.reach(pasted)
  | PasteClipboard => QuickAndSlow.reach(clipboard)
  | Undo => QuickAndSlow.reach(undone)
  | Redo => QuickAndSlow.reach(redone)
  | Edit(Project(_)) => QuickAndSlow.reach(projected)
  | Edit(Probe(_)) => QuickAndSlow.reach(probed)
  /* Only the gestures named above have counters. Every key, including
     any new edit, still goes through check_edit. */
  | Edit(_)
  | Tab => ();

let check_edit = after => {
  let syntax = edited(after);
  MeasuredOnce.check(~measured=syntax.measured, syntax.segment);
  QuickAndSlow.reach(steps);
  /* Printer.of_zipper measures another segment with the projectors open. */
  if (!Id.Map.is_empty(syntax.projectors)) {
    let source = Zipper.unselect_and_zip(~erase_buffer=true, zipper(after));
    MeasuredOnce.check(Printer.invocations(source));
    QuickAndSlow.reach(opened);
  };
};

let after_every_key = keys => {
  run(
    ~attempt=count_action,
    ~observe=(_, _, _, after) => check_edit(after),
    keys,
  );
  true;
};

let repeated = segment => {
  Alcotest.(check(bool))(
    "original",
    true,
    MeasuredOnce.measured_once(segment),
  );
  Alcotest.(check(bool))(
    "measured_once rejects missing entries",
    false,
    MeasuredOnce.measured_once(~measured=Measured.empty, segment),
  );
  Alcotest.(check(bool))(
    "measured_once rejects a repeated id",
    false,
    MeasuredOnce.measured_once(segment @ segment),
  );
};

let controls = [
  Alcotest.test_case("repeat an edited piece", `Quick, () =>
    run(
      ~attempt=_ => (),
      ~observe=(_, _, _, after) => repeated(edited(after).segment),
      type_keys("1"),
    )
  ),
  Alcotest.test_case("repeat a printed piece", `Quick, () =>
    CodeWithStatics.Model.mk_from_exp(
      ~ctx=ExpToSegment.in_scope_everywhere,
      ~settings=Language.CoreSettings.on,
      ~root=Exp,
      Language.IdTagged.FreshGrammar.Exp.int(1),
    ).
      editor.
      syntax.
      segment
    |> repeated
  ),
];

/* Limit prefixes in quick runs. A single block can type a whole string. */
let short_histories =
  QCheck.Gen.(
    map(
      keys => List.take(keys, 7),
      histories_of(~max_blocks=6, ~slide=oneof_list(projector_starts), ()),
    )
  );
let edits =
  QuickAndSlow.law(
    ~quick=2,
    ~count=100,
    ~aims=[
      steps,
      opened,
      copied,
      cut,
      pasted,
      clipboard,
      undone,
      redone,
      projected,
      probed,
    ],
    ~slow_cases=
      QCheck.make(
        ~print=show,
        ~shrink,
        histories_of(~slide=slide_slice(~max_lines=25), ()),
      ),
    "measured_once after every key",
    QCheck.make(~print=show, ~shrink, short_histories),
    after_every_key,
  );

let results = aim("results");
let elaborations = aim("elaborations");
let auxiliary = aim("other views");
let proof = aim("proof drawings");
let globals = {
  ...Test_ExplainThis.globals,
  inject_global: _ => Ui_effect.Ignore,
};
let probes = aim("probe drawings");
let inspector = aim("inspector drawings");
let hidden = aim("hidden steps");
let missing = aim("missing steps");
let visible = aim("visible reductions");
let induction = aim("induction subjects");

let drawing = (count, seg, measured) => {
  MeasuredOnce.check(~measured, seg);
  QuickAndSlow.reach(count);
};

let editor = (count, model: CodeSelectable.Model.t) => {
  let syntax = model.editor.syntax;
  drawing(count, syntax.segment, syntax.measured);
};

let inspect = info_map =>
  Code.observing(drawing(inspector), ~f=() =>
    Test_CursorInspector.infos_in(info_map)
    |> List.iter(~f=info =>
         ignore(
           CursorInspector.view(
             ~globals,
             {
               ...Cursor.empty,
               inspected: Some(info),
             },
           ),
         )
       )
  );

/* Focus each actual sample in turn, so windowing cannot leave one out. */
let probe = (~statics, ~term_data, sample: Language.Sample.t) => {
  let id = sample.syntax_id;
  let syntax = CachedSyntax.refractor_syntax_piece(id, term_data);
  let info =
    ProjectorInfo.mk_info(
      ~show_implicit_quantifiers=false,
      ProjectorCore.mk(~id, Probe, syntax, ""),
      ~sample_focus={
        ...Language.Sample.Focus.init,
        call_stack: sample.call_stack,
      },
      ~statics,
      ~dynamics=
        Id.Map.singleton(
          Language.FunctionSugar.sample_id(id, statics),
          [sample],
        ),
      ~elaborated=None,
    );
  let observe = seg => {
    MeasuredOnce.check(seg);
    QuickAndSlow.reach(probes);
  };
  open Test_ProbeDrawer;
  ignore(view(~observe, info, plain));
  ignore(view(~observe, info, update(info, SetDrawerMode(true), plain)));
};

/* A step can be hidden or waiting for a click. Both have an editor. */
let rec trace = (s: StepperBase.step_model) => {
  let count =
    if (StepperBase.StepKind.is_missing_step(s.step_kind)) {
      missing;
    } else if (Util.Calc.get_saved_exc(~print="step visibility", s.hidden)) {
      hidden;
    } else {
      visible;
    };
  editor(count, Util.Calc.get_saved_exc(~print="step", s.editor));
  switch (s.next_step, s.step_kind) {
  /* Every successor has its own editor, regardless of how we got there. */
  | (Some(next), _) => trace(next)
  | (
      None,
      MissingStep({ next_steps: Calculated(AvailableSteps([_, ..._])), _ }),
    ) =>
    true
  | (None, MissingStep({ next_steps: Calculated(AvailableSteps([])), _ })) =>
    false
  /* Only a missing step with a calculated list of choices can tell us
     whether another click is possible. */
  | (None, _) => failwith("no calculated final step")
  };
};

module Case = InductionCase.F(StepperBase.Stepper);

/* Give a case the calculated stepper and a hypothesis to display. */
let induction_case = (~globals, step: StepperBase.step_model, e) => {
  let binding: Language.Binding.t = {
    id: Id.mk(),
    name: "h",
  };
  ignore(
    Case.view(
      ~globals,
      ~inject=_ => Ui_effect.Ignore,
      ~take_focus=_ => Ui_effect.Ignore,
      ~hide_stepper=Ui_effect.Ignore,
      ~remove_case=Ui_effect.Ignore,
      ~focus=None,
      {
        ...Case.init,
        step,
        last_exp: step.expr,
        hypotheses: Calculated([(binding, e)]),
      },
    ),
  );
};

let proof_views = (e, info_map, m: StepperView.Model.t) => {
  open Test_StepperPasses;
  let click = (action, m: StepperView.Model.t) =>
    step(e, at_end(action, m.root), m);
  let selected = click(EditorAction(Select(All)), m);
  let rewriting =
    click(StepKindAction(MissingStep(ProposeRewrite)), selected);
  let core = globals.settings.core;
  let core = {
    ...core,
    evaluation: {
      ...core.evaluation,
      enable_proof: true,
    },
  };
  let globals = {
    ...globals,
    settings: {
      ...globals.settings,
      core,
    },
  };
  let ctx_entry = List.hd_exn(Language.ProofCtx.add_exp("h", e, []));
  Code.observing(
    drawing(proof),
    ~f=() => {
      ignore(
        AssumptionBox.View.view(
          ~globals,
          ~info_map,
          ~env=Language.Builtins.env_init,
          ~active_selection=None,
          { ctx_entry: ctx_entry },
        ),
      );
      induction_case(~globals, rewriting.root, e);
    },
  );
};

let stepper = (e, info_map) => {
  open Test_StepperPasses;
  let rec visit = (model: StepperView.Model.t) =>
    if (trace(model.root)) {
      visit(step(e, at_end(StepForward(0), model.root), model));
    } else {
      proof_views(e, info_map, model);
    };
  visit(calc(Util.Calc.NewValue(e), StepperView.Model.init));
};

let table = value => {
  let cell = (_, seg) => CodeViewable.view_segment(~globals, seg);
  Code.observing(
    drawing(auxiliary),
    ~f=() => {
      ignore(
        TableCore.heading_view(ProjectorInfo.utility_hidden, cell, "a label"),
      );
      ignore(
        TableCore.value_view(ProjectorInfo.utility_hidden, cell, value),
      );
    },
  );
};

let other_views = (result, source, info_map) => {
  let settings = {
    ...globals.settings,
    core: {
      ...Language.CoreSettings.on,
      dynamics: false,
    },
  };
  Code.observing(drawing(elaborations), ~f=() =>
    ignore(
      EvalResult.View.view(
        ~globals={
          ...globals,
          settings,
        },
        ~signal=_ => Ui_effect.Ignore,
        ~inject=_ => Ui_effect.Ignore,
        ~selected=None,
        ~locked=true,
        result,
      ),
    )
  );
  Code.observing(
    drawing(auxiliary),
    ~f=() => {
      ignore(
        ToolResultView.render_segment(
          ~globals,
          AgentToolResult.segment_of_diff_text(source),
        ),
      );
      let sidebar = {
        ...settings.sidebar,
        debug_show_raw: false,
        debug_expanded: ["InfoExp", "user_term", "elab_term"],
      };
      let globals = {
        ...globals,
        settings: {
          ...settings,
          sidebar,
          context_inspector: false,
        },
      };
      Test_CursorInspector.infos_in(info_map)
      |> List.find(
           ~f=
             fun
             | Language.Info.InfoExp(_) => true
             /* Only InfoExp can open the debug path selected above. */
             | _ => false,
         )
      |> Option.iter(~f=info => {
           ignore(
             DebugSidebar.view(
               ~globals,
               ~cursor={
                 ...Cursor.empty,
                 info: Some(info),
               },
             ),
           )
         });
    },
  );
};

let prints = source => {
  let settings = {
    ...Language.CoreSettings.on,
    probe_all: true,
  };
  let MakeTerm.{ term, term_data, _ } =
    MakeTerm.from_zip_for_sem(AtOnce.zipper(source), ~root=Exp);
  let statics =
    CachedStatics.init_from_term(~settings, ~is_dynamic_term=false, term);
  let result =
    EvalResult.Update.calculate(
      ~settings,
      ~queue_worker=None,
      ~is_edited=true,
      statics,
      EvalResult.Model.init,
    );
  switch (result.display) {
  | Evaluation(Calculated(Some((value, model)))) =>
    editor(results, model);
    table(value);
  /* The fixture needs both the evaluated value for the table and
     its result editor. No other display can exercise both drawings. */
  | _ => failwith("expected an evaluation display")
  };
  EvalResult.Model.probe_results(result)
  |> Option.value_exn
  |> Id.Map.data
  |> List.concat
  |> List.iter(~f=probe(~term_data, ~statics=statics.info_map));
  other_views(result, source, statics.info_map);
  inspect(statics.info_map);
  editor(induction, InductionStep.init(~exp=statics.elaborated, ()).scrut);
  stepper(statics.elaborated, statics.info_map);
  true;
};

let programs =
  QuickAndSlow.law(
    ~quick=1,
    ~count=60,
    ~aims=[
      results,
      elaborations,
      auxiliary,
      proof,
      probes,
      inspector,
      induction,
      hidden,
      missing,
      visible,
    ],
    ~slow_cases=
      QCheck.make(
        ~print=Fn.id,
        QCheck.Gen.oneof([
          QCheck_Util.gen_program_with_fuel(
            ~fuel=QCheck.Gen.int_range(2, 5),
            ~stuck=true,
          ),
          Test_ShownReadsBack.source(~quick=true),
          QCheck.Gen.map(
            (d: Test_ModuleDisplay.draw) => d.program,
            Test_ModuleDisplay.draws,
          ),
        ]),
      ),
    "measured_once in results, probes, cursor types and the stepper",
    QCheck.make(~print=Fn.id, Test_ShownReadsBack.source(~quick=true)),
    prints,
  );

let examples = (~speed=`Slow, name, visit) =>
  Alcotest.test_case(
    name,
    speed,
    () => {
      let count = ref(0);

      let check = (~measured=?, seg) => {
        MeasuredOnce.check(~measured?, seg);
        incr(count);
      };
      Code.observing(
        (seg, measured) => check(~measured, seg),
        ~f=() => visit(seg => check(seg)),
      );
      Printf.printf("%d segments\n", count^);

      Alcotest.(check(bool))("drew examples", true, count^ > 0);
    },
  );

let rules =
  Alcotest.test_case(
    "every displayed premise, conclusion and condition",
    `Slow,
    () => {
      let count = ref(0);
      List.iter(
        Language.Rule.all,
        ~f=rule => {
          let spec = Language.RuleSpec.of_spec(rule);
          let before = count^;
          Code.observing(
            (seg, measured) => {
              MeasuredOnce.check(~measured, seg);
              incr(count);
            },
            ~f=
              () =>
                ignore(
                  DrvExplainThis.deduction_view(
                    ~spec,
                    ~rule=Some(Language.RuleImage.to_image(rule)),
                    ~color_map=ColorSteps.empty,
                    ~globals,
                  ),
                ),
          );
          let conditions =
            List.count(spec.tests, ~f=(t: Language.RuleSpec.test) =>
              switch (t.term) {
              | Ignore(_) => false
              /* Only Ignore suppresses a side condition. Every other
                 formula must contribute one drawing, even for a new rule. */
              | _ => true
              }
            );
          Alcotest.(check(int))(
            Language.Rule.show(rule),
            List.length(spec.prems) + 1 + conditions,
            count^ - before,
          );
        },
      );
      Printf.printf("%d segments\n", count^);
    },
  );

/* Place shared propositions in the context and conclusion. */
let derivations = {
  open Test_Derivation;
  let atoms =
    QCheck.Gen.oneof_list([d_var("A"), d_var("B"), d_truth, d_falsity]);
  let cases =
    QCheck.Gen.(
      let* context = list_size(int_range(1, 5), atoms);
      let* a = oneof_list(context);
      let* b = oneof_list(context);
      let+ combine = oneof_list([d_and, d_or, d_impl]);
      d_entail(d_ctx(context), combine(a, b))
    );
  let drawings = aim("judgments");
  QuickAndSlow.law(
    ~quick=3,
    ~count=100,
    ~aims=[drawings],
    "measured_once in generated judgments",
    QCheck.make(~print=print_drv, cases),
    judgment => {
      Code.observing(drawing(drawings), ~f=() =>
        ignore(
          DrvExplainThis.deduction_view(
            ~spec={
              prems: [],
              concl: judgment,
              tests: [],
            },
            ~rule=None,
            ~color_map=ColorSteps.empty,
            ~globals,
          ),
        )
      );
      true;
    },
  );
};

let lesson = (spec: Tutorial.spec) => {
  let model =
    TutorialMode.Model.of_spec(
      ~settings=globals.settings.core,
      ~instructor_mode=false,
      spec,
    )
    |> TutorialMode.Update.calculate(
         ~settings=globals.settings.core,
         ~autoprobe_mode=Off,
         ~is_edited=true,
         ~schedule_action=_ =>
         ()
       );
  ignore(
    TutorialMode.View.view(
      ~globals,
      ~signal=_ => Ui_effect.Ignore,
      ~inject=_ => Ui_effect.Ignore,
      ~inject_explainthis=_ => Ui_effect.Ignore,
      ~selection=None,
      ~is_first=false,
      ~is_last=false,
      model,
    ),
  );
  TutorialReferencePanel.of_lesson(spec)
  |> Option.iter(~f=context =>
       ignore(
         TutorialReferencePanel.view(
           ~globals,
           ~explain_this_inject=_ => Ui_effect.Ignore,
           ~editor=model.cells.user_impl.editor,
           context,
         ),
       )
     );
};

let static_probes = () => {
  let (one, _) = Test_TypeProjToggle.probe_on_one("let x : Bool = 1 in x");
  List.iter(["Expected", "Self", "Dynamic"], ~f=model =>
    ignore(Test_TypeProj.reading(InfoExp(one), model))
  );
};

let repeated_livelit = trigger =>
  Alcotest.test_case(
    "expand twice " ++ trigger,
    `Quick,
    () => {
      let expansions = ref(0);
      run(
        ~attempt=_ => (),
        ~observe=
          (_, _, _, after) => {
            check_edit(after);
            expansions := Id.Map.length(edited(after).projectors);
          },
        [Edit(Paste("=")), Edit(Paste(trigger)), Edit(Paste(trigger))],
      );
      Alcotest.(check(int))("both livelits expanded", 2, expansions^);
    },
  );

/* Load every source editor, including the judgments of saved derivations. */
let bundled = () => {
  let count = ref(0);
  let visit = z => {
    let syntax = CachedSyntax.init(z);
    MeasuredOnce.check(~measured=syntax.measured, syntax.segment);
    incr(count);
  };
  List.iter(Init.documentation_slides, ~f=((_, p)) =>
    visit(PersistentZipper.unpersist(p, ~root=Exp))
  );
  List.iter(Test_FastParseCorpus.bundled_exercise_editors(), ~f=((_, z)) =>
    visit(z)
  );
  List.iter(TutorialText.all(), ~f=spec =>
    ignore(Tutorial.map(spec, visit, visit))
  );
  Printf.printf("%d source editors\n", count^);
  Alcotest.(check(bool))("loaded editors", true, count^ > 0);
};

let tests = (
  "MeasuredOnce",
  controls
  @ edits
  @ programs
  @ [
    examples(
      "Explain This forms and examples",
      ExplainExamples.visit(~globals),
    ),
    examples(
      ~speed=`Quick,
      "derivation documentation",
      DerivationExamples.visit,
    ),
    rules,
    examples("configuration slides", check =>
      List.iter(ConfigurationMode.Model.all_of_config_type, ~f=c =>
        check(Test_ConfigurationMode.pieces_of(c))
      )
    ),
    Alcotest.test_case(
      "deferred application in Explain This",
      `Quick,
      () => {
        let docs =
          Test_CursorInspector.infos("f(_)")
          |> List.concat_map(~f=Test_ExplainThis.swept_docs);
        let d =
          List.find_exn(docs, ~f=(d: ExplainThis.doc) =>
            Poly.equal(d.form.id, ExplainThisForm.DeferredApExp)
          );
        MeasuredOnce.check(d.form.syntactic_form);
      },
    ),
  ]
  @ derivations
  @ [
    examples("built-in context", _ =>
      ignore(
        ContextInspector.ctx_view(
          ~globals,
          Language.Builtins.ctx_init(Some(Int)),
        ),
      )
    ),
    examples("tutorial cells and embedded examples", _ =>
      with_fake_dom(() => List.iter(TutorialText.all(), ~f=lesson))
    ),
    examples("type projector readings", _ => static_probes()),
  ]
  @ List.map(livelit_triggers, ~f=repeated_livelit)
  @ [Alcotest.test_case("bundled source editors", `Slow, bundled)],
);
