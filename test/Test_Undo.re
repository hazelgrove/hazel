open Alcotest;
open Web;

/* Integration tests for the page-level undo/redo mechanics in History.re.
 * These drive History.Update.update with real page actions, the same code
 * path the UI uses (Globals(ActiveEditor(_)) for edits, Globals(Undo/Redo)
 * for history navigation). */

let mk_model = (): History.Model.t => {
  let globals = Globals.Model.init();
  let (default_current, slides) = Lazy.force(Init.startup).scratch;
  let default_names = List.map(~f=fst, slides);
  let scratch =
    ScratchMode.Persist.load_all(
      "scratch",
      ~settings=globals.settings.core,
      ~default_names,
      ~default_current,
    );
  let editors: Editors.Model.t = Scratch(scratch);
  let page: Page.Model.t = {
    globals,
    editors,
    explain_this: ExplainThisModel.init,
    selection: Editors.Selection.default_selection(editors),
  };
  {
    current: page,
    undo_stack: [],
    redo_stack: [],
  };
};

/* What a test wants of the mode or exercise it set up; any other fails. */
let unexpected = (found, _) => fail("unexpected " ++ found);
let in_mode =
    (
      ~scratch=unexpected("Scratch"),
      ~documentation=unexpected("Documentation"),
      ~tutorial=unexpected("Tutorial"),
      ~exercises=unexpected("Exercises"),
      ~config=unexpected("Config"),
      editors: Editors.Model.t,
    ) =>
  switch (editors) {
  | Scratch(m) => scratch(m)
  | Documentation(m) => documentation(m)
  | Tutorial(m) => tutorial(m)
  | Exercises(m) => exercises(m)
  | Config(m) => config(m)
  };
let in_exercise =
    (
      ~code=unexpected("code exercise"),
      ~derivation=unexpected("derivation exercise"),
      ~theorem=unexpected("theorem exercise"),
      exercise: ExercisesMode.Model.exercise,
    ) =>
  switch (exercise) {
  | Code(e) => code(e)
  | Derivation(e) => derivation(e)
  | Theorem(e) => theorem(e)
  };

let apply_scheduling =
    (~schedule_action, model: History.Model.t, action: Page.Update.t)
    : History.Model.t =>
  History.Update.update(
    ~import_log=_ => (),
    ~get_log_and=_ => (),
    ~schedule_action,
    action,
    model,
  ).
    model;

let apply = apply_scheduling(~schedule_action=_ => ());

let rec apply_with_scheduled =
        (model: History.Model.t, action: Page.Update.t): History.Model.t => {
  let queued = ref([]);
  let updated =
    apply_scheduling(
      ~schedule_action=a => queued := queued^ @ [a],
      model,
      action,
    );
  List.fold(~init=updated, ~f=apply_with_scheduled, queued^);
};

let insert = (s: string): Page.Update.t =>
  Globals(ActiveEditor(Insert(s)));
let move_right: Page.Update.t =
  Globals(ActiveEditor(Move(Local(Right, ByChar))));
let undo: Page.Update.t = Globals(Undo);
let redo: Page.Update.t = Globals(Redo);

let text_of = (model: History.Model.t): string =>
  Page.Update.get_editor(model.current).editor.state.zipper
  |> Haz3lcore.Zipper.zip
  |> Haz3lcore.Printer.of_segment(~holes="?", ~refractors=[]);

let set = (a: Settings.Update.t): Page.Update.t => Globals(Set(a));
let hover: Page.Update.t =
  set(ExplainThis(SetHighlight(Hover(Haz3lcore.Id.mk()))));
let unset_hover: Page.Update.t = set(ExplainThis(SetHighlight(UnsetHover)));

let undo_len = (model: History.Model.t) => List.length(model.undo_stack);
let redo_len = (model: History.Model.t) => List.length(model.redo_stack);
let settings_of = (m: History.Model.t) => m.current.globals.settings;
let settings_update =
  Settings.Update.update(~mode=Scratch, ~tutorial_reference_available=false);
let check_highlight =
  check(
    testable(
      ExplainThisModel.Settings.pp_highlight,
      ExplainThisModel.Settings.equal_highlight,
    ),
  );

let with_editors = (m: History.Model.t, editors): History.Model.t => {
  ...m,
  current: {
    ...m.current,
    editors,
    selection: Editors.Selection.default_selection(editors),
  },
};

let scratchpad_of = (m: History.Model.t): ScratchMode.Scratchpad.code =>
  switch (m.current.editors) {
  | Scratch(s) =>
    switch (List.nth_exn(s.scratchpads, s.current).kind) {
    | Code(code) => code
    | Drv(_) => fail("expected code")
    }
  | Documentation(_)
  | Tutorial(_)
  | Exercises(_)
  | Config(_) => fail("expected scratch mode")
  };

let assistant = (a: Agent.Update.Action.t): Page.Update.t =>
  Editors(Scratch(AgentAction(a)));
let chat_id = (m: History.Model.t) =>
  scratchpad_of(m).agent.chat_system.current;
let transcript = (m: History.Model.t, id): list(string) =>
  ChatSystem.Utils.find_chat(id, scratchpad_of(m).agent.chat_system)
  |> Chat.Utils.linearize
  |> List.map(~f=(msg: Message.Model.t) => msg.content);
let says = (m: History.Model.t, id, content): bool =>
  List.mem(transcript(m, id), content, ~equal=String.equal);
let llm_reply = (~tool_calls=[], content, id): Agent.Update.Action.t =>
  HandleLLMResponse(
    {
      content,
      tool_calls,
      usage: None,
      reasoning: None,
    },
    id,
    1,
    0,
  );

/* Whether two pages show the same editor state, chats and settings, physically. A
   restored page is rebuilt around the present chats, so is not itself the old
   one. */
let same_parts = (a: History.Model.t, b: History.Model.t): bool => {
  let (x, y) = (scratchpad_of(a), scratchpad_of(b));
  phys_equal(x.editor.editor.editor.state, y.editor.editor.editor.state)
  && phys_equal(x.agent, y.agent)
  && phys_equal(a.current.globals.settings, b.current.globals.settings);
};

/* Setting changes preserve both directions of editor history. */
let settings_law = {
  let id = Haz3lcore.Id.mk();
  let left_alone: list(Settings.Update.t) = [
    Sidebar(ToggleShow),
    Sidebar(SwitchPanel(Problems)),
    Sidebar(Problems(ToggleCollapsed("", Syntax))),
    Sidebar(Problems(ToggleEditorCollapsed("x"))),
    Sidebar(Problems(ToggleFlat)),
    Sidebar(Problems(ToggleExpanded(id))),
    Sidebar(ToggleDebugRaw),
    Sidebar(ToggleDebugExpanded("x")),
    Sidebar(ToggleWorkerEncoding(Marshal)),
    Sidebar(ToggleSettingsFolded("x")),
    ContextInspector,
    ShowLogPanel,
    ShowDebugPanel,
    Benchmark,
    ExplainThis(ToggleShowFeedback),
    ExplainThis(SetHighlight(Toggle)),
    AutoprobeMode,
    SetAutoprobe(All),
    FormatShortcut(Spaces),
    CompletionDisplay(Quiver),
    SampleStickyInPlace,
    Evaluation(ShowSettings),
    SetShortcutOverrides([("Undo", None)]),
    Evaluation(ForceShowRecord),
    Captions,
    SecondaryIcons,
    Statics,
    Dynamics,
    ProbeAll,
    AutoReindent,
    FormatShortcut(Breaks),
    SelectionChunkiness,
    Assist,
    Elaborate,
    InstructorMode,
    DisplayWarnings,
    FlipAnimations,
    CompletionDisplay(Hidden),
    ToggleLineNumbers,
    ToggleRelativeLineNumbers,
    ShowRowLines,
    ShowIncrementalDeco,
    IncrementalEval,
    SimpleIndication,
    Evaluation(ShowRecord),
    Evaluation(EnableProof),
    Evaluation(ShowCaseClauses),
    Evaluation(ShowFnBodies),
    Evaluation(ShowAscriptionSteps),
    Evaluation(ShowAscriptions),
    Evaluation(ShowCaseSteps),
    Evaluation(ShowFixpoints),
    Evaluation(ShowLookups),
    Evaluation(ShowFilters),
    Evaluation(ShowHiddenSteps),
    Evaluation(ProjectTables),
  ];
  let check_state = (action, step, ~settings, ~text, ~undo, ~redo, m) => {
    let what = Settings.Update.show(action) ++ ", " ++ step;
    check(
      string,
      what,
      Settings.Store.serialize(settings_of(settings)),
      Settings.Store.serialize(settings_of(m)),
    );
    check(string, what ++ ": program", text_of(text), text_of(m));
    check(int, what ++ ": undo steps", undo, undo_len(m));
    check(int, what ++ ": redo steps", redo, redo_len(m));
  };
  test_case(
    "undo and redo of a program leave preferences alone",
    `Quick,
    () => {
      let blank = mk_model();
      let edited = apply(blank, insert("1"));
      let no_step = action => {
        let state = check_state(action);
        let now = apply(edited, set(action));
        let undone = apply(now, undo);
        let settings = now;
        state("undo", ~settings, ~text=blank, ~undo=0, ~redo=1, undone);
        let again = apply(undone, set(action));
        let settings = again;
        apply(again, redo)
        |> state("redo", ~settings, ~text=edited, ~undo=1, ~redo=0);
      };
      List.iter(left_alone, ~f=no_step);
    },
  );
};

/* `retype` sets the title, module name and prompt to what is given. */
let title_case = (label, spec, retype, toggle_editing) =>
  test_case(
    label,
    `Quick,
    () => {
      let texts = (m: History.Model.t) =>
        switch (m.current.editors) {
        | Exercises(exercises) =>
          switch (ExercisesMode.Model.get_current(exercises)) {
          | Code({ editors: { title, module_name, prompt, _ }, _ })
          | Derivation({ editors: { title, module_name, prompt, _ }, _ })
          | Theorem({ title, module_name, prompt, _ }) => (
              title,
              module_name,
              prompt,
            )
          }
        | Scratch(_)
        | Documentation(_)
        | Tutorial(_)
        | Config(_) => fail("expected exercise mode")
        };
      let title = m => fst3(texts(m));
      let rename = title => List.hd_exn(retype((title, "", "")));
      let editing = (m: History.Model.t) =>
        switch (m.current.editors) {
        | Exercises(exercises) =>
          switch (ExercisesMode.Model.get_current(exercises)) {
          | Code(ex) => ex.editing_flags.editing_title
          | Derivation(ex) => ex.editing_flags.editing_title
          | Theorem(ex) => ex.editing_flags.editing_title
          }
        | Scratch(_)
        | Documentation(_)
        | Tutorial(_)
        | Config(_) => fail("expected exercise mode")
        };
      let m = apply(mk_model(), set(InstructorMode));
      let exercise =
        ExercisesMode.Model.exercise_of_spec(
          ~settings=m.current.globals.settings,
          ~instructor_mode=true,
          spec,
        );
      let m =
        with_editors(
          m,
          Exercises({
            current: 0,
            exercises: [exercise],
          }),
        );
      let renamed = apply(m, rename("New title"));
      check(string, "renamed", "New title", title(renamed));
      check(int, "one entry", undo_len(m) + 1, undo_len(renamed));
      let restored = apply(renamed, undo);
      check(string, "original title", title(m), title(restored));
      check(
        string,
        "redo rename",
        "New title",
        title(apply(restored, redo)),
      );
      List.iter(
        retype(texts(restored)),
        ~f=same => {
          let unchanged = apply(restored, same);
          let what = Page.Update.show(same);
          check(
            int,
            what ++ ": no entry",
            undo_len(restored),
            undo_len(unchanged),
          );
          check(int, what ++ ": redo kept", 1, redo_len(unchanged));
        },
      );
      let (title_, module_name, prompt) = texts(restored);
      List.iter(
        retype((title_ ++ "x", module_name ++ "x", prompt ++ "x")), ~f=other =>
        check(
          int,
          Page.Update.show(other) ++ ": an entry",
          undo_len(restored) + 1,
          undo_len(apply(restored, other)),
        )
      );
      let replacement = apply(restored, rename("Other title"));
      check(int, "new rename clears redo", 0, redo_len(replacement));
      /* as the confirm button does: rename, then close the editor */
      let confirmed =
        List.fold(
          [toggle_editing, rename("New title"), toggle_editing],
          ~init=m,
          ~f=apply,
        );
      let undone = apply(confirmed, undo);
      check(bool, "undo leaves the editor closed", false, editing(undone));
      check(bool, "so does redo", false, editing(apply(undone, redo)));
      let open_ = apply(apply(confirmed, toggle_editing), undo);
      check(bool, "an open editor stays open", true, editing(open_));
    },
  );

/* Evaluation results are what the newest few undo entries keep (see
   History.entries_with_results). A model has none until the page
   evaluates, so mark every cell with a pending eval id
   (EvalResult.Model.init has none) and look for the mark in entries. */
let marker_id = Haz3lcore.Id.mk();
let map_cells =
    (f: CellEditor.Model.t => CellEditor.Model.t, m: Page.Model.t)
    : Page.Model.t => {
  ...m,
  editors: Editors.Model.map_editors(~cell=f, m.editors),
};
let mark_cell = (c: CellEditor.Model.t): CellEditor.Model.t => {
  ...c,
  result: {
    ...c.result,
    pending_eval_ids: Haz3lcore.Id.Map.singleton(marker_id, ()),
  },
};
let mark_page_results = (m: Page.Model.t): Page.Model.t =>
  map_cells(mark_cell, m);
let mark_results = (model: History.Model.t): History.Model.t => {
  ...model,
  current: mark_page_results(model.current),
};
let has_results = (e: Updated.t(History.Model.entry)): bool => {
  let found = ref(false);
  let _ =
    map_cells(
      c => {
        if (!Haz3lcore.Id.Map.is_empty(c.result.pending_eval_ids)) {
          found := true;
        };
        c;
      },
      e.model.state,
    );
  found^;
};
let with_results = (stack: list(Updated.t(History.Model.entry))): int =>
  List.count(stack, ~f=has_results);
let edits = (m: History.Model.t, n: int): History.Model.t =>
  List.fold(List.init(n, ~f=Fn.id), ~init=m, ~f=(m, _) =>
    apply(m, insert("1"))
  );
let repeat = (m: History.Model.t, action: Page.Update.t, n: int) =>
  List.fold(List.init(n, ~f=Fn.id), ~init=m, ~f=(m, _) => apply(m, action));

/* Inspect the cells independently of map_editors, through the Problems
   sidebar. Restore without an edit: marking the source changed could mask
   a cache that calculate doesn't know it must rebuild. */
let check_rebuild = (page: Page.Model.t) => {
  let visible = p =>
    Page.Update.get_problem_editors(p) |> List.concat_map(~f=snd);
  let settings = page.globals.settings;
  let settings = {
    ...settings,
    core: {
      ...settings.core,
      show_implicit_quantifiers: true,
    },
  };
  let page = {
    ...page,
    globals: {
      ...page.globals,
      settings,
    },
  };
  let stored = History.slim(~drop_results=true, page);
  let cells = visible(stored);
  check(bool, "has visible editors", false, List.is_empty(cells));
  List.iter(cells, ~f=(c: CodeEditable.Model.t) =>
    check(
      bool,
      "no syntax or statics in the entry",
      true,
      phys_equal(
        c.editor.syntax,
        Lazy.force(CodeWithStatics.Model.stale_syntax),
      )
      && phys_equal(c.statics, Haz3lcore.CachedStatics.empty),
    )
  );
  let restored =
    Page.Update.calculate(
      ~schedule_action=_ => (),
      ~is_edited=false,
      ~dynamics=false,
      stored,
    );
  let text = p => List.map(visible(p), ~f=CodeEditable.Model.to_string);
  check(list(string), "same programs", text(page), text(restored));
  List.iter(
    visible(restored),
    ~f=(c: CodeEditable.Model.t) => {
      let syntax = c.editor.syntax;
      check(
        bool,
        "fresh syntax with this cell's type information",
        true,
        !syntax.old
        && !Language.Id.Map.is_empty(c.statics.info_map)
        && phys_equal(syntax.shape_info_map, c.statics.info_map)
        && syntax.shape_show_implicit_quantifiers,
      );
    },
  );
};

/* Pins */

let focus_action = (a: Haz3lcore.Action.sample_focus): Page.Update.t =>
  Globals(ActiveEditor(Project(SampleFocus(a))));
/* The stack is never checked against samples during update. */
let call_stack: Language.CallStack.t = [
  {
    id: Haz3lcore.Id.mk(),
    name: Some("f"),
    fn_def_id: None,
  },
];
let pin: Page.Update.t = focus_action(TogglePin(call_stack));
let focus_of = (model: History.Model.t): Language.Sample.Focus.t =>
  Page.Update.get_editor(model.current).editor.state.zipper.refractors.
    sample_focus;
let pinned = (model: History.Model.t) =>
  Option.is_some(focus_of(model).pinned_stack);

/* Probe UI actions */

/* "1" with a manual probe on it; placing one needs statics. */
let with_probe = (): History.Model.t => {
  CodeWithStatics.StaticsDebounce.force_on_next := true;
  let m =
    apply(mk_model(), insert("1"))
    |> History.Update.calculate(
         ~schedule_action=_ => (),
         ~is_edited=true,
         ~dynamics=false,
       );
  apply(m, Globals(ActiveEditor(Probe(ToggleManual))));
};
let probe_model = (model: History.Model.t): string => {
  let z = Page.Update.get_editor(model.current).editor.state.zipper;
  snd(List.hd_exn(z.refractors.manuals)).model;
};
/* The first manual probe's model after a probe-local action, as
 * ProjectorView computes it. */
let probe_updated =
    (model: History.Model.t, a: Haz3lcore.ProbeProj.action): string => {
  let z = Page.Update.get_editor(model.current).editor.state.zipper;
  let (id, entry: Haz3lcore.Refractors.entry) =
    List.hd_exn(z.refractors.manuals);
  let (module P) = Haz3lcore.ProjectorInit.to_module(Probe);
  let syntax: Haz3lcore.Base.piece =
    Secondary({
      id: Haz3lcore.Id.mk(),
      content: Whitespace(" "),
    });
  let info =
    Haz3lcore.ProjectorInfo.mk_info(
      ~show_implicit_quantifiers=false,
      Haz3lcore.ProjectorCore.mk(~id, Probe, syntax, entry.model),
      ~sample_focus=z.refractors.sample_focus,
      ~statics=Language.Statics.Map.empty,
      ~dynamics=Language.Dynamics.Map.empty,
      ~elaborated=None,
    );
  let action =
    Haz3lcore.ProbeProj.sexp_of_action(a) |> Sexplib.Sexp.to_string;
  P.update(entry.model, info, action);
};
/* A probe-local action on the first manual probe, as ProjectorView sends it. */
let probe_local =
    (model: History.Model.t, a: Haz3lcore.ProbeProj.action): Page.Update.t =>
  Globals(
    ActiveEditor(Project(SetModel(0, Probe, probe_updated(model, a)))),
  );
/* Whether model_step keeps SetModel(0, kind, new_model) an undo step. */
let model_step_historic =
    (
      before: CodeEditable.Model.t,
      kind: Haz3lcore.ProjectorCore.Kind.t,
      new_model: string,
    )
    : bool =>
  CodeEditable.Update.model_step(
    Project(SetModel(0, kind, new_model)),
    before,
    Updated.return(before),
  ).
    historic;

/* Steppers */

let stepper_exp =
  lazy(
    Haz3lcore.Parser.to_term("(1 + 2) + (3 + 4)", ~root=Language.Sort.Exp)
    |> Option.value_exn
  );
/* [is_new]: the program and its context were calculated again. */
let calculate_stepper =
    (
      ~exp=Lazy.force(stepper_exp),
      ~settings=Util.Calc.OldValue(Language.CoreSettings.on),
      ~is_new=false,
      m: StepperView.Model.t,
    )
    : StepperView.Model.t => {
  let input = x => is_new ? Util.Calc.NewValue(x) : Util.Calc.OldValue(x);
  StepperView.Update.calculate(
    ~settings,
    ~ctx=
      input(
        Language.SemanticCtx.of_ctx_and_env(
          Language.Builtins.ctx_init(None),
          Language.Builtins.env_init,
        ),
      ),
    input(exp),
    m,
  );
};
let rec last_step = (s: StepperBase.step_model): StepperBase.step_model =>
  Option.value_map(s.next_step, ~default=s, ~f=last_step);
/* An action on the last step, which is where a click lands. */
let at_last_step = (a: StepperBase.step_action, m: StepperView.Model.t) => {
  let rec wrap = (s: StepperBase.step_model): StepperBase.step_action =>
    switch (s.next_step) {
    | Some(n) => NextStep(wrap(n))
    | None => a
    };
  StepperView.Update.update(~settings=Settings.Model.init, wrap(m.root), m).
    model
  |> calculate_stepper;
};
let stepper_action = (a: StepperBase.step_kind_action) =>
  at_last_step(StepKindAction(a));
/* Two steps taken by hand. */
let stepped = () =>
  calculate_stepper(StepperView.Model.init)
  |> at_last_step(StepForward(0))
  |> at_last_step(StepForward(0));
let steps_of = (m: StepperView.Model.t): string =>
  StepperView.Model.persist(m)
  |> StepperView.Model.sexp_of_persistent
  |> Sexp.to_string;
/* Whether any Calc.saved in it, however deep, holds a value. Only for a
   stepper whose caches were dropped: a cached editor has no sexp. */
let has_caches = (m: StepperView.Model.t): bool =>
  String.is_substring(
    Sexp.to_string(StepperView.Model.sexp_of_t(m)),
    ~substring="Calculated",
  );
/* has_caches for a proof: the editors of an induction have no sexp. */
let caches_dropped = (m: StepperView.Model.t): bool => {
  let pending = (c: Util.Calc.saved(_)) =>
    switch (c) {
    | Pending => true
    | Calculated(_) => false
    };
  let stale = (e: CodeEditable.Model.t) =>
    phys_equal(
      e.editor.syntax,
      Lazy.force(CodeWithStatics.Model.stale_syntax),
    )
    && phys_equal(e.statics, Haz3lcore.CachedStatics.empty);
  let rec step = (s: StepperBase.step_model) =>
    pending(s.expr)
    && pending(s.editor)
    && pending(s.hidden)
    && pending(s.proof_validity)
    && pending(s.editor_info_map)
    && step_kind(s.step_kind)
    && Option.for_all(s.next_step, ~f=step)
  and step_kind = (k: StepperBase.step_kind_model) =>
    switch (k) {
    | SingleStep(s) => pending(s.evalobj) && pending(s.next_exp)
    | InductionStep(s) =>
      stale(s.scrut)
      && pending(s.elab_scrut_raw)
      && pending(s.elab_scrut_sub)
      && pending(s.scrut_ty)
      && pending(s.scrut_co_ctx)
      && pending(s.result)
      && pending(s.join_exp)
      && pending(s.is_exhaustive)
      && pending(s.validity)
      && List.for_all(s.cases, ~f=case =>
           stale(case.pattern)
           && pending(case.elab_pattern)
           && pending(case.inner_exp)
           && pending(case.last_exp)
           && pending(case.inner_ctx)
           && pending(case.hypotheses)
           && pending(case.pattern_info)
           && step(case.step)
         )
    | ForallStep(s) =>
      pending(s.inner_exp)
      && pending(s.inner_ctx)
      && pending(s.result_function)
      && step(s.inner_stepper)
    | MissingStep(s) =>
      pending(s.next_steps)
      && pending(s.refls)
      && pending(s.selected_id)
      && pending(s.selected_exp)
      && pending(s.full_exp)
      && pending(s.cached_env)
    | AxiomStep(s) => pending(s.next_exp)
    | AlgebriteStep(s) => pending(s.next_exp)
    };
  pending(m.cached_elab_subst) && step(m.root);
};
let rewrite_editor = (m: StepperView.Model.t): CodeEditable.Model.t =>
  switch (last_step(m.root).step_kind) {
  | MissingStep({ open_box: RewritesOpen({ editor, _ }), _ }) => editor
  | MissingStep({ open_box: AxiomsOpen(_) | NoneOpen, _ })
  | SingleStep(_)
  | InductionStep(_)
  | ForallStep(_)
  | AxiomStep(_)
  | AlgebriteStep(_) => fail("expected an open rewrite box")
  };
let rewrite_text = m => CodeEditable.Model.to_string(rewrite_editor(m));

let edit = (a: Haz3lcore.Action.t): Page.Update.t =>
  Globals(ActiveEditor(a));

let zipper = (m: History.Model.t) =>
  Page.Update.get_editor(m.current).editor.state.zipper;

let ids = m =>
  Haz3lcore.(Segment.IDs.all(Zipper.unselect_and_zip(zipper(m))));

let back = edit(Move(Local(Left, ByChar)));
let backspace = edit(Destruct(Local(Left, ByChar)));

let hole_identity =
  test_case(
    "only the replacement hole inherits the deleted id, until refill",
    `Quick,
    () => {
      let typed = apply(mk_model(), insert("a"));
      let hole = apply(typed, backspace);
      let filled = apply(hole, insert("b"));
      let same = List.equal(Haz3lcore.Id.equal, ids(typed));
      check(bool, "deletion", true, same(ids(hole)));
      check(bool, "refill", true, same(ids(filled)));
    },
  );

/* Deleting the [ left its id for the next hole, but undo brought the [
   back first. The new ( and the old [ looked like parts of one form. */
let undone_deletion =
  test_case(
    "type beside a delimiter that undo brought back",
    `Quick,
    () => {
      let m =
        [
          insert("["),
          insert("a"),
          back,
          backspace,
          undo,
          back,
          insert("f"),
        ]
        |> List.fold_left(~init=mk_model(), ~f=apply);
      check(
        bool,
        "distinct pieces after f",
        false,
        List.contains_dup(ids(m), ~compare=Haz3lcore.Id.compare),
      );
      check(string, "program", "f([a", text_of(apply(m, insert("("))));
    },
  );

let undo_space =
  test_case(
    "a hole restored by undo still stands for the typed space",
    `Quick,
    () => {
      let m =
        [insert("1"), insert("2"), back, insert(" "), insert("+")]
        |> List.fold_left(~init=mk_model(), ~f=apply);
      check(string, "first time", "1 +2", text_of(m));
      let again = apply(apply(m, undo), insert("+"));
      check(string, "after undo", text_of(m), text_of(again));
    },
  );

/* The page has one short-lived notice, including on repeated Undo. */
let with_notice = f => {
  module Js = Js_of_ocaml.Js;
  let el =
    Js.Unsafe.eval_string(
      {|({textContent: "", classList: {visible:false,add(){this.visible=true}, remove(){this.visible=false}}})|},
    );
  let get = id =>
    String.equal(Js.to_string(id), "history-toast") ? Js.some(el) : Js.null;
  FakePage.with_props(
    FakePage.document(),
    [("getElementById", Js.Unsafe.inject(Js.wrap_callback(get)))],
    () =>
    f(() =>
      Js.to_bool(Js.Unsafe.get(Js.Unsafe.get(el, "classList"), "visible"))
        ? Js.to_string(Js.Unsafe.get(el, "textContent")) : ""
    )
  );
};

let history_notice =
  test_case(
    "Undo and redo report empty history for the current slide",
    `Quick,
    TestStore.with_clean_store(() => {
      Editors.StoreMode.save(Tutorial);
      let empty = History.Model.load();
      let edited = apply(empty, insert("2"));
      let next = m => apply(m, Editors(Tutorial(SwitchExercise(1))));
      let other = next(edited);
      let redo_elsewhere = next(apply(edited, undo));
      with_notice(message => {
        let refused = (m, action, expected) => {
          let after = apply(m, action);
          check(bool, "unchanged history", true, phys_equal(m, after));
          check(string, "notice", expected, message());
        };
        refused(empty, undo, "Nothing to undo");
        refused(other, undo, "Nothing to undo");
        refused(redo_elsewhere, redo, "Nothing to redo");
        refused(empty, redo, "Nothing to redo");
        let _ = apply(edited, undo);
        check(
          string,
          "successful undo dismisses the empty redo notice",
          "",
          message(),
        );
      });
    }),
  );

let preview = (node, text) =>
  assistant(
    LoadTimelineSegment(
      Haz3lcore.AgentToolResult.segment_of_text(text),
      node,
    ),
  );

/* Across a sequence of previews the selected node follows the program,
   the first original stays available and a later reply stays live. */
let preview_law =
  QuickAndSlow.law(
    ~quick=4,
    ~count=40,
    "undo and redo between previews keep the latest reply and the first original",
    QCheck.make(
      ~print=QCheck.Print.list(QCheck.Print.int),
      QCheck.Gen.(list_size(int_range(2, 6), int_bound(3))),
    ),
    nodes => {
      let original = apply(mk_model(), insert("1"));
      let id = chat_id(original);
      let text = i => Int.to_string(i + 2);
      let viewing =
        List.fold(nodes, ~init=original, ~f=(m, i) =>
          apply(m, preview(i, text(i)))
        );
      let replied =
        apply(
          Test_SaveLeft.busy(viewing),
          assistant(llm_reply("latest", id)),
        );
      let check_node = (m, i) => {
        check(string, "program", text(i), text_of(m));
        check(
          option(int),
          "node",
          Some(i),
          scratchpad_of(m).agent.active_timeline_node,
        );
        check(bool, "reply", true, says(m, id, "latest"));
        check(
          string,
          "original",
          "1",
          text_of(apply(m, assistant(RestoreOriginal))),
        );
      };
      let back =
        List.fold(
          List.rev(nodes),
          ~init=replied,
          ~f=(m, i) => {
            check_node(m, i);
            apply(m, undo);
          },
        );
      check(
        option(int),
        "left the preview",
        None,
        scratchpad_of(back).agent.active_timeline_node,
      );
      let _ =
        List.fold(
          nodes,
          ~init=back,
          ~f=(m, i) => {
            let m = apply(m, redo);
            check_node(m, i);
            m;
          },
        );
      true;
    },
  );

let tests = (
  "Undo",
  [
    hole_identity,
    undone_deletion,
    undo_space,
    history_notice,
    test_case(
      "only the immediate undo can remove a newly added slide",
      `Quick,
      TestStore.with_clean_store(() => {
        let names = m =>
          ScratchMode.Model.scratchpad_names(Test_SaveLeft.scratchpads(m));
        let a = mk_model();
        let b = apply(a, Editors(Scratch(AddSlide)));
        let back = apply(b, undo);
        check(list(string), "B gone", names(a), names(back));
        check(
          list(string),
          "immediate redo",
          names(b),
          names(apply(back, redo)),
        );
        let edited = apply(apply(b, Test_SaveLeft.slide(0)), insert("5"));
        let on_b = m => {
          let b = apply(m, Test_SaveLeft.slide(1));
          with_notice(message => {
            check(bool, "B stays", true, phys_equal(b, apply(b, undo)));
            check(string, "notice", "Nothing to undo", message());
          });
        };
        on_b(edited);
        on_b(apply(edited, undo));
        let later = apply(apply(back, insert("5")), undo);
        check(
          list(string),
          "addition redo expired",
          names(a),
          names(apply(apply(later, redo), redo)),
        );
      }),
    ),
    test_case(
      "ten letters on A undo before the deletion of B",
      `Quick,
      TestStore.with_clean_store(() => {
        let b = apply(mk_model(), Editors(Scratch(AddSlide)));
        let written = apply(b, insert("7"));
        let a =
          Test_SaveLeft.confirming(() =>
            apply(written, Editors(Scratch(DeleteSlide)))
          );
        let letters = "abcdefghij";
        let typed =
          String.fold(letters, ~init=a, ~f=(m, c) =>
            apply(m, insert(String.of_char(c)))
          );
        check(string, "ten letters", letters, text_of(typed));
        let erased =
          List.foldi(
            String.to_list(letters),
            ~init=typed,
            ~f=(i, m, _) => {
              let next = apply(m, undo);
              let left = String.length(letters) - i - 1;
              check(
                int,
                "only A",
                1,
                List.length(Test_SaveLeft.scratchpads(next).scratchpads),
              );
              check(
                string,
                "one letter at a time",
                left == 0 ? text_of(a) : String.prefix(letters, left),
                text_of(next),
              );
              next;
            },
          );
        let restored = apply(erased, undo);
        check(
          int,
          "eleventh undo restores B",
          1,
          Test_SaveLeft.scratchpads(restored).current,
        );
        check(string, "B's text", "7", text_of(restored));
        let earlier = apply(restored, undo);
        check(string, "B's own undo", text_of(b), text_of(earlier));
        let back = apply(earlier, redo);
        check(string, "redo B's edit before deleting B", "7", text_of(back));
        let alone = apply(back, redo);
        check(
          int,
          "only A again",
          1,
          List.length(Test_SaveLeft.scratchpads(alone).scratchpads),
        );
        check(
          string,
          "redo the letters on A",
          letters,
          text_of(repeat(alone, redo, 10)),
        );
      }),
    ),
    test_case(
      "editing C does not delay recovery of B from A or redo on B",
      `Quick,
      TestStore.with_clean_store(() => {
        let a = apply(mk_model(), insert("1"));
        let b = apply(apply(a, Editors(Scratch(AddSlide))), insert("2"));
        let blank_c = apply(b, Editors(Scratch(AddSlide)));
        let select = (m, i) => apply(m, Test_SaveLeft.slide(i));
        let deleted =
          Test_SaveLeft.confirming(() =>
            apply(select(blank_c, 1), Editors(Scratch(DeleteSlide)))
          );
        let edited = apply(select(deleted, 1), insert("3"));
        let restored = apply(select(edited, 0), undo);
        check(
          int,
          "B is back in place",
          1,
          Test_SaveLeft.scratchpads(restored).current,
        );
        check(string, "B's text", "2", text_of(restored));
        check(
          string,
          "A's older edit stays",
          "1",
          text_of(select(restored, 0)),
        );
        let c = select(restored, 2);
        check(string, "C's newer edit stays", "3", text_of(c));
        let erased = apply(c, undo);
        check(
          string,
          "C is blank again",
          text_of(blank_c),
          text_of(erased),
        );
        let again = apply(select(erased, 1), redo);
        check(
          int,
          "redo B's deletion",
          2,
          List.length(Test_SaveLeft.scratchpads(again).scratchpads),
        );
        check(string, "back on A", "1", text_of(again));
        check(
          string,
          "redo C's edit",
          "3",
          text_of(apply(select(again, 1), redo)),
        );
      }),
    ),
    test_case(
      "undo entries don't keep syntax; it is rebuilt on restore",
      `Quick,
      () => {
        let m0 = mk_model();
        check_rebuild(m0.current);
        let scratch = in_mode(~scratch=Fn.id, m0.current.editors);
        check_rebuild({
          ...m0.current,
          editors: Documentation(scratch),
        });
        let m1 = apply(m0, insert("1"));
        let entry = List.hd_exn(m1.undo_stack).model.state;
        check(
          bool,
          "stored syntax is the shared stale placeholder",
          true,
          phys_equal(
            Page.Update.get_editor(entry).editor.syntax,
            Lazy.force(CodeWithStatics.Model.stale_syntax),
          ),
        );
        check(
          bool,
          "which calculate rebuilds",
          true,
          Page.Update.get_editor(entry).editor.syntax.old,
        );
      },
    ),
    test_case(
      "an old result releases the incremental cache and evaluates to the same value",
      `Quick,
      () => {
        let term = Test_Evaluator_Prelude.parse_exp("let x = 1 + 2 in x");
        let evaluate = result => Test_EvalResult.calculate(result, term);
        let cached = (result: EvalResult.Model.t) =>
          !
            Language.IncrEval.is_empty(
              Util.Calc.get_saved(Language.IncrEval.empty, result.incr_eval),
            );
        let value = result =>
          EvalResult.Model.get_value(result) |> Option.value_exn;
        let before = evaluate(EvalResult.Model.init);
        check(bool, "evaluation filled the cache", true, cached(before));
        let stored = EvalResult.Model.drop_results(before);
        check(bool, "released the cache", false, cached(stored));
        let restored = evaluate(stored);
        check(bool, "rebuilt the cache", true, cached(restored));
        check(
          bool,
          "same value",
          true,
          Language.Exp.fast_equal_with_annotations(
            value(before),
            value(restored),
          ),
        );
      },
    ),
    test_case(
      "only the newest entries keep evaluation results",
      `Quick,
      () => {
        let m = edits(mark_results(mk_model()), 20);
        check(
          int,
          "entries past the newest few dropped their results",
          History.entries_with_results,
          with_results(m.undo_stack),
        );
      },
    ),
    test_case(
      "undo and redo keep the results bound on both stacks",
      `Quick,
      () => {
        let m = edits(mark_results(mk_model()), 30);
        let m = repeat(m, undo, 25);
        let m = repeat(m, redo, 25);
        check(
          bool,
          "undo stack keeps results on at most the newest few entries",
          true,
          with_results(m.undo_stack) <= History.entries_with_results,
        );
        let m = repeat(m, undo, 25);
        check(
          bool,
          "redo stack keeps results on at most the newest few entries",
          true,
          with_results(m.redo_stack) <= History.entries_with_results,
        );
        let m = apply(m, insert("1"));
        check(int, "an edit clears the redo stack", 0, redo_len(m));
        check(
          bool,
          "and the undo stack is still bounded",
          true,
          with_results(m.undo_stack) <= History.entries_with_results,
        );
      },
    ),
    test_case(
      "slimming Tutorial entries replaces every editor's syntax",
      `Quick,
      () => {
        let m = mk_model();
        let globals = m.current.globals;
        let spec = Lazy.force(List.hd_exn(TutorialSettings.lessons).spec);
        let unbuilt: TutorialsMode.Exercise.t = {
          title: "not shown yet",
          model: lazy(fail("slimming built a lesson")),
        };
        let editors: Editors.Model.t =
          Tutorial({
            current: 0,
            exercises: [
              TutorialsMode.Exercise.of_model(
                TutorialMode.Model.of_spec(
                  ~settings=globals.settings.core,
                  ~instructor_mode=false,
                  spec,
                ),
              ),
              unbuilt,
            ],
          });
        let page: Page.Model.t = {
          ...m.current,
          editors,
          selection: Editors.Selection.default_selection(editors),
        };
        let stale = Lazy.force(CodeWithStatics.Model.stale_syntax);
        check_rebuild(page);
        let lessons =
          in_mode(~tutorial=m => m.exercises, History.slim(page).editors);
        let ex = Lazy.force(List.hd_exn(lessons).model);
        check(
          bool,
          "a lesson not yet shown stays unbuilt",
          false,
          Lazy.is_val(List.nth_exn(lessons, 1).model),
        );
        check(
          bool,
          "part editors hold the placeholder",
          true,
          phys_equal(ex.editors.your_impl.syntax, stale),
        );
        check(
          bool,
          "stitched cells hold the placeholder",
          true,
          phys_equal(ex.cells.user_impl.editor.editor.syntax, stale)
          && phys_equal(ex.cells.hidden_tests.editor.editor.syntax, stale),
        );
        check(
          bool,
          "stitched cells have no statics",
          true,
          phys_equal(
            ex.cells.user_impl.editor.statics,
            Haz3lcore.CachedStatics.empty,
          ),
        );
      },
    ),
    test_case(
      "a finished lesson keeps its check mark in an old entry",
      `Quick,
      () => {
        let m = mk_model();
        let lesson =
          TutorialMode.Model.of_spec(
            ~settings=m.current.globals.settings.core,
            ~instructor_mode=false,
            Lazy.force(List.hd_exn(TutorialSettings.lessons).spec),
          );
        let test_map: Language.TestMap.t =
          Language.TestMap.extend(
            (
              marker_id,
              {
                exp: Language.Exp.fresh(EmptyHole),
                status: Pass,
                hint: None,
              },
            ),
            Language.TestMap.empty,
          );
        let hidden_tests: CellEditor.Model.t = {
          ...lesson.cells.hidden_tests,
          result: {
            ...EvalResult.Model.init,
            dynamics:
              Util.Calc.Calculated(
                Some({
                  probe_map: Language.Sample.Map.empty,
                  test_results: Language.TestResults.mk_results(test_map),
                  theorems: [],
                }),
              ),
          },
        };
        let finished: TutorialMode.Model.t = {
          ...lesson,
          cells: {
            ...lesson.cells,
            hidden_tests,
          },
        };
        /* the lesson on screen is another one, so undo won't evaluate
           the finished one again */
        let editors: Editors.Model.t =
          Tutorial({
            current: 0,
            exercises:
              List.map(
                ~f=TutorialsMode.Exercise.of_model,
                [lesson, finished],
              ),
          });
        let old =
          History.slim(
            ~drop_results=true,
            {
              ...m.current,
              editors,
              selection: Editors.Selection.default_selection(editors),
            },
          );
        let marks =
          in_mode(
            ~tutorial=
              m =>
                List.map(m.exercises, ~f=e =>
                  TutorialMode.Model.all_tests_passed(Lazy.force(e.model))
                ),
            old.editors,
          );
        check(list(bool), "check marks", [false, true], marks);
      },
    ),
    test_case(
      "slimming Config entries replaces the syntax and honors drop_results",
      `Quick,
      () => {
        let m = mark_results(mk_model());
        let cell =
          in_mode(
            ~scratch=
              m =>
                switch (List.nth_exn(m.scratchpads, m.current).kind) {
                | Code({ editor, _ }) => editor
                | Drv(_) => fail("expected Code scratchpad")
                },
            m.current.editors,
          );
        let editors: Editors.Model.t =
          Config({
            current: 0,
            configs: [(ColorScheme, cell)],
          });
        let page: Page.Model.t = {
          ...m.current,
          editors,
          selection: Editors.Selection.default_selection(editors),
        };
        check_rebuild(page);
        let config_cell = (p: Page.Model.t) =>
          in_mode(~config=m => snd(List.hd_exn(m.configs)), p.editors);
        let kept = config_cell(History.slim(page));
        check(
          bool,
          "syntax is the placeholder",
          true,
          phys_equal(
            kept.editor.editor.syntax,
            Lazy.force(CodeWithStatics.Model.stale_syntax),
          ),
        );
        check(
          bool,
          "results are kept by default",
          true,
          !Haz3lcore.Id.Map.is_empty(kept.result.pending_eval_ids),
        );
        check(
          bool,
          "results are dropped on request",
          true,
          Haz3lcore.Id.Map.is_empty(
            config_cell(History.slim(~drop_results=true, page)).result.
              pending_eval_ids,
          ),
        );
      },
    ),
    test_case(
      "slimming Exercises entries slims Code, Derivation, and Theorem exercises",
      `Quick,
      () => {
        let m = mk_model();
        let globals = m.current.globals;
        let stale = Lazy.force(CodeWithStatics.Model.stale_syntax);
        let is_stale_editor = (e: Haz3lcore.Editor.t) =>
          phys_equal(e.syntax, stale);
        let is_slim_cell = (~dropped: bool, c: CellEditor.Model.t) =>
          is_stale_editor(c.editor.editor)
          && phys_equal(c.editor.statics, Haz3lcore.CachedStatics.empty)
          && Bool.equal(
               Haz3lcore.Id.Map.is_empty(c.result.pending_eval_ids),
               dropped,
             );
        let thm_id = Haz3lcore.Id.mk();
        let sample_thm: Theorems.Model.theorem = {
          ...Theorems.Model.theorem_init("rev_rev"),
          ctx: Util.Calc.Calculated(Language.Ctx.empty),
        };
        let specs =
          QuickAndSlow.is_quick_run
            ? List.map(
                [`Code, `Derivation, `Theorem],
                ~f=Test_SaveLeft.first_spec,
              )
            : ExerciseSettings.exercises;
        let exercises =
          List.map(specs, ~f=spec =>
            switch (
              ExercisesMode.Model.exercise_of_spec(
                ~settings=globals.settings.core,
                ~instructor_mode=false,
                spec,
              )
            ) {
            | Theorem(tm) =>
              ExercisesMode.Model.Theorem({
                ...tm,
                cells: {
                  ...tm.cells,
                  theorem: {
                    ...tm.cells.theorem,
                    result: {
                      ...tm.cells.theorem.result,
                      theorems: {
                        thm_map:
                          Language.Id.Map.singleton(thm_id, sample_thm),
                        thms: Util.Calc.Calculated([thm_id]),
                      },
                    },
                  },
                },
              })
            | Code(_) as e
            | Derivation(_) as e => e
            }
          );
        let editors: Editors.Model.t =
          Exercises({
            current: 0,
            exercises,
          });
        let page: Page.Model.t =
          mark_page_results({
            ...m.current,
            editors,
            selection: Editors.Selection.default_selection(editors),
          });
        List.iter(exercises, ~f=exercise =>
          check_rebuild({
            ...page,
            editors:
              Exercises({
                current: 0,
                exercises: [exercise],
              }),
          })
        );
        let check_exercises = (~drop_results: bool) => {
          let slimmed = History.slim(~drop_results, page);
          let saw_code = ref(false);
          let saw_drv = ref(false);
          let saw_thm = ref(false);
          List.iter(
            in_mode(~exercises=m => m.exercises, slimmed.editors),
            ~f=
              fun
              | Code(ex) => {
                  saw_code := true;
                  check(
                    bool,
                    "Code part editors hold stale placeholder",
                    true,
                    List.for_all(
                      CodeExercise.editors(ex.editors),
                      ~f=is_stale_editor,
                    ),
                  );
                  let cells = [
                    ex.cells.test_validation,
                    ex.cells.user_impl,
                    ex.cells.user_tests,
                    ex.cells.prelude,
                    ex.cells.instructor,
                    ex.cells.hidden_tests,
                    ...ex.cells.hidden_bugs,
                  ];
                  check(
                    bool,
                    "Code stitched cells are slimmed",
                    true,
                    List.for_all(
                      cells,
                      ~f=is_slim_cell(~dropped=drop_results),
                    ),
                  );
                }
              | Derivation(ex) => {
                  saw_drv := true;
                  check(
                    bool,
                    "Derivation part editors hold stale placeholder",
                    true,
                    List.for_all(
                      DerivationExercise.editors(ex.editors),
                      ~f=is_stale_editor,
                    ),
                  );
                  let tree_cells =
                    ex.cells.trees
                    |> List.concat_map(~f=Util.Tree.flatten)
                    |> List.filter_map(~f=Fn.id);
                  check(
                    bool,
                    "Derivation has non-empty tree cells",
                    true,
                    !List.is_empty(tree_cells),
                  );
                  let cells = [
                    ex.cells.prelude,
                    ex.cells.setup,
                    ...tree_cells,
                  ];
                  check(
                    bool,
                    "Derivation stitched cells are slimmed",
                    true,
                    List.for_all(
                      cells,
                      ~f=is_slim_cell(~dropped=drop_results),
                    ),
                  );
                }
              | Theorem(ex) => {
                  saw_thm := true;
                  let cells = [
                    ex.cells.prelude,
                    ex.cells.lemmas,
                    ex.cells.theorem,
                  ];
                  check(
                    bool,
                    "Theorem cells are slimmed",
                    true,
                    List.for_all(
                      cells,
                      ~f=is_slim_cell(~dropped=drop_results),
                    ),
                  );
                  let thms = ex.cells.theorem.result.theorems;
                  let preserved = Language.Id.Map.find(thms.thm_map, thm_id);
                  check(
                    bool,
                    "Theorem proof map entry is preserved",
                    true,
                    Option.is_some(preserved),
                  );
                  if (drop_results) {
                    check(
                      bool,
                      "Theorem eval caches (thms/ctx) are cleared on drop_results",
                      true,
                      Option.is_none(Util.Calc.get_saved_opt(thms.thms))
                      && Option.is_none(
                           Util.Calc.get_saved_opt(
                             Option.value_exn(preserved).ctx,
                           ),
                         ),
                    );
                  };
                },
          );
          check(
            bool,
            "covered Code, Derivation, and Theorem exercises",
            true,
            saw_code^ && saw_drv^ && saw_thm^,
          );
        };
        check_exercises(~drop_results=false);
        check_exercises(~drop_results=true);
      },
    ),
    test_case(
      "Exercises mode undo/redo bounds results and rebuilds syntax on restore",
      `Quick,
      () => {
        let base = mk_model();
        let globals = base.current.globals;
        let code_spec = Test_SaveLeft.first_spec(`Code);
        let editors: Editors.Model.t =
          Exercises({
            current: 0,
            exercises: [
              ExercisesMode.Model.exercise_of_spec(
                ~settings=globals.settings.core,
                ~instructor_mode=false,
                code_spec,
              ),
            ],
          });
        let m0: History.Model.t = {
          current:
            mark_page_results({
              ...base.current,
              editors,
              selection:
                Exercises(Code(Cell(CodeExercise.YourImpl, MainEditor))),
            }),
          undo_stack: [],
          redo_stack: [],
        };
        let t0 = text_of(m0);
        let m = edits(m0, 20);
        check(
          int,
          "Exercises undo stack keeps results on only the newest entries",
          History.entries_with_results,
          with_results(m.undo_stack),
        );
        let m = repeat(m, undo, 15);
        check(
          bool,
          "Exercises redo stack also bounds results",
          true,
          with_results(m.redo_stack) <= History.entries_with_results,
        );
        let m = repeat(m, undo, 5);
        check(
          string,
          "undoing all edits restores original text",
          t0,
          text_of(m),
        );
        let calc =
          History.Update.calculate(
            ~schedule_action=_ => (),
            ~is_edited=true,
            ~dynamics=false,
            m,
          );
        check(
          bool,
          "calculate rebuilds fresh syntax after Exercises restore",
          false,
          Page.Update.get_editor(calc.current).editor.syntax.old,
        );
      },
    ),
    test_case(
      "slimming derivation slides in Scratch and Documentation",
      `Quick,
      () => {
        let base = mk_model();
        let globals = base.current.globals;
        let stale = Lazy.force(CodeWithStatics.Model.stale_syntax);
        let drv_name = List.hd_exn(Init.documentation_drv_slide_names());
        let drv_spec =
          Option.value_exn(Init.find_documentation_drv_spec(drv_name));
        let drv_model =
          DerivationExerciseMode.Model.of_spec(
            ~settings=globals.settings.core,
            ~instructor_mode=false,
            drv_spec,
          );
        let sp: ScratchMode.Scratchpad.t = {
          name: drv_name,
          kind: Drv(drv_model),
          dormant: false,
        };
        let scratch_model: ScratchMode.Model.t = {
          current: 0,
          scratchpads: [sp],
        };
        let check_drv_mode =
            (mk_editors: ScratchMode.Model.t => Editors.Model.t) => {
          let editors = mk_editors(scratch_model);
          let page =
            mark_page_results({
              ...base.current,
              editors,
              selection:
                Scratch(Drv(InCell(DerivationExercise.Setup, MainEditor))),
            });
          check_rebuild(page);
          let extract_drv = (p: Page.Model.t) => {
            let drv = (m: ScratchMode.Model.t) =>
              switch (List.hd_exn(m.scratchpads).kind) {
              | Drv(dm) => dm
              | Code(_) => fail("expected a Drv slide")
              };
            in_mode(~scratch=drv, ~documentation=drv, p.editors);
          };
          let check_one = (~drop_results: bool) => {
            let dm = extract_drv(History.slim(~drop_results, page));
            check(
              bool,
              "derivation slide part editors hold stale placeholder",
              true,
              List.for_all(DerivationExercise.editors(dm.editors), ~f=e =>
                phys_equal(e.syntax, stale)
              ),
            );
            let tree_cells =
              dm.cells.trees
              |> List.concat_map(~f=Util.Tree.flatten)
              |> List.filter_map(~f=Fn.id);
            check(
              bool,
              "derivation slide has tree cells",
              true,
              !List.is_empty(tree_cells),
            );
            let all_cells = [dm.cells.prelude, dm.cells.setup, ...tree_cells];
            check(
              bool,
              "derivation slide cells are slimmed and honor drop_results",
              true,
              List.for_all(all_cells, ~f=c =>
                phys_equal(c.editor.editor.syntax, stale)
                && phys_equal(
                     c.editor.statics,
                     Haz3lcore.CachedStatics.empty,
                   )
                && Bool.equal(
                     Haz3lcore.Id.Map.is_empty(c.result.pending_eval_ids),
                     drop_results,
                   )
              ),
            );
          };
          check_one(~drop_results=false);
          check_one(~drop_results=true);
        };
        check_drv_mode(sm => Scratch(sm));
        check_drv_mode(sm => Documentation(sm));
        /* Edit + undo + calculate on a Scratch derivation slide */
        let editors: Editors.Model.t = Scratch(scratch_model);
        let m0: History.Model.t = {
          current: {
            ...base.current,
            editors,
            selection:
              Scratch(Drv(InCell(DerivationExercise.Setup, MainEditor))),
          },
          undo_stack: [],
          redo_stack: [],
        };
        let t0 = text_of(m0);
        let m1 = apply(m0, insert("1"));
        let entry = List.hd_exn(m1.undo_stack).model.state;
        check(
          bool,
          "derivation undo entry stores stale placeholder",
          true,
          phys_equal(Page.Update.get_editor(entry).editor.syntax, stale),
        );
        let m2 = apply(m1, undo);
        check(
          string,
          "undo restores derivation setup text",
          t0,
          text_of(m2),
        );
        let calc =
          History.Update.calculate(
            ~schedule_action=_ => (),
            ~is_edited=true,
            ~dynamics=false,
            m2,
          );
        check(
          bool,
          "calculate rebuilds fresh derivation syntax on restore",
          false,
          Page.Update.get_editor(calc.current).editor.syntax.old,
        );
      },
    ),
    test_case(
      "dropping results keeps an open stepper and clears its caches",
      `Quick,
      () => {
        let stepper = stepped();
        let theorem: Theorems.Model.theorem = {
          ...Theorems.Model.theorem_init("t"),
          stepper_view: stepper,
        };
        let model: EvalResult.Model.t = {
          ...EvalResult.Model.init,
          elab: Util.Calc.Calculated(Language.Exp.fresh(EmptyHole)),
          pending_eval_ids: Haz3lcore.Id.Map.singleton(marker_id, ()),
          display: Stepper(stepper),
          theorems: {
            thm_map: Haz3lcore.Id.Map.singleton(marker_id, theorem),
            thms: Util.Calc.Calculated([marker_id]),
          },
        };
        check(
          bool,
          "a step has a cached editor before",
          false,
          Poly.equal(
            Util.Calc.map_saved(_ => (), stepper.root.editor),
            Util.Calc.Pending,
          ),
        );
        let dropped = EvalResult.Model.drop_results(model);
        let kept =
          switch (dropped.display) {
          | Stepper(s) => s
          | Evaluation(_) => fail("stepper was replaced by evaluation")
          };
        let kept_theorem =
          Haz3lcore.Id.Map.find_exn(dropped.theorems.thm_map, marker_id).
            stepper_view;
        List.iter(
          [kept, kept_theorem],
          ~f=s => {
            check(string, "steps kept", steps_of(stepper), steps_of(s));
            check(bool, "no step keeps a cache", false, has_caches(s));
            check(
              string,
              "and calculate rebuilds the same steps",
              steps_of(stepper),
              steps_of(calculate_stepper(s)),
            );
          },
        );
        check(
          bool,
          "elaboration dropped",
          true,
          Poly.equal(dropped.elab, Util.Calc.Pending),
        );
        check(
          bool,
          "pending eval ids dropped",
          true,
          Haz3lcore.Id.Map.is_empty(dropped.pending_eval_ids),
        );
      },
    ),
    test_case(
      "dropping a stepper's caches keeps a half-typed rewrite",
      `Quick,
      () => {
        let stepper =
          stepper_action(MissingStep(ProposeRewrite), stepped())
          |> stepper_action(
               MissingStep(RewriteEditorAction(Perform(Insert("42")))),
             );
        check(string, "typed", "42", rewrite_text(stepper));
        let dropped = StepperView.Model.drop_caches(stepper);
        check(string, "kept", "42", rewrite_text(dropped));
        check(
          bool,
          "without its syntax",
          true,
          phys_equal(
            rewrite_editor(dropped).editor.syntax,
            Lazy.force(CodeWithStatics.Model.stale_syntax),
          ),
        );
        check(
          string,
          "and after calculate",
          "42",
          rewrite_text(calculate_stepper(dropped)),
        );
      },
    ),
    test_case(
      "a proof keeps its assumptions filter",
      `Quick,
      () => {
        let filter = (m: StepperView.Model.t) =>
          switch (last_step(m.root).step_kind) {
          | MissingStep({ open_box: AxiomsOpen(box), _ }) =>
            Util.Calc.get_value(box.filter)
          | _ => fail("expected open assumptions")
          };
        let before =
          stepped()
          |> at_last_step(EditorAction(Select(All)))
          |> stepper_action(MissingStep(ToggleAxioms))
          |> stepper_action(MissingStep(AxiomBoxAction(SetFilter("rev"))));
        check(string, "typed", "rev", filter(before));
        let restored =
          StepperView.Model.drop_caches(before)
          |> calculate_stepper(~is_new=true);
        check(string, "restored", "rev", filter(restored));
      },
    ),
    test_case(
      "an old entry of a proof keeps the selection its open box is drawn at",
      `Quick,
      () => {
        let typed =
          stepped()
          |> at_last_step(EditorAction(Select(All)))
          |> stepper_action(MissingStep(ProposeRewrite))
          |> stepper_action(
               MissingStep(RewriteEditorAction(Perform(Insert("10")))),
             );
        let assumptions =
          stepped()
          |> at_last_step(EditorAction(Select(All)))
          |> stepper_action(MissingStep(ToggleAxioms));
        let selected = (m: StepperView.Model.t): string =>
          switch (last_step(m.root).editor) {
          | Calculated(e) =>
            e.editor.state.zipper.selection.content
            |> Haz3lcore.Printer.of_segment(~holes="?", ~refractors=[])
          | Pending => "nothing"
          };
        /* The expression that a rewrite or an assumption would replace. */
        let to_replace = (m: StepperView.Model.t) =>
          switch (last_step(m.root).step_kind) {
          | MissingStep(s) =>
            Util.Calc.get_saved(None, s.selected_exp) |> Option.is_some
          | SingleStep(_)
          | InductionStep(_)
          | ForallStep(_)
          | AxiomStep(_)
          | AlgebriteStep(_) => fail("expected an unfinished proof")
          };
        List.iter(
          [typed, assumptions],
          ~f=before => {
            check(string, "selected", "3 + 7", selected(before));
            /* On the page the proof is a result, whose settings and program
               are calculated again after an undo, and a theorem's context is
               new too. */
            let drop_and_restore = proof => {
              let old =
                EvalResult.Model.drop_results({
                  ...EvalResult.Model.init,
                  cached_settings:
                    Util.Calc.Calculated(Language.CoreSettings.on),
                  display: Stepper(proof),
                });
              let dropped =
                switch (old.display) {
                | Stepper(s) => s
                | Evaluation(_) => fail("stepper was replaced by evaluation")
                };
              check(
                bool,
                "the steps before it keep no editor",
                true,
                Poly.equal(
                  Util.Calc.map_saved(_ => (), dropped.root.editor),
                  Util.Calc.Pending,
                ),
              );
              calculate_stepper(
                ~settings=
                  Util.Calc.set(
                    Language.CoreSettings.on,
                    old.cached_settings,
                  ),
                ~is_new=true,
                dropped,
              );
            };
            let restored = drop_and_restore(before);
            check(string, "still selected", "3 + 7", selected(restored));
            check(bool, "and found in the step", true, to_replace(restored));
            /* Later passes, and an entry made after them, find it too. */
            let again = drop_and_restore(calculate_stepper(restored));
            check(string, "selected again", "3 + 7", selected(again));
            check(bool, "and found again", true, to_replace(again));
          },
        );
      },
    ),
    test_case(
      "dropping a stepper's caches reaches the editors of an induction",
      `Quick,
      () => {
        let scrut: Language.Exp.t =
          Language.Exp.fresh(Atom(Int(Bigint.of_int(7))));
        let stepper = at_last_step(AddInduction(Some(scrut)), stepped());
        let rec scrut_of = (s: StepperBase.step_model) =>
          switch (s.step_kind, s.next_step) {
          | (InductionStep({ scrut, _ }), _) => scrut
          /* a step of any other kind has its next step beside it */
          | (_, Some(next)) => scrut_of(next)
          | (_, None) => fail("expected an induction step")
          };
        let scrut_editor = (m: StepperView.Model.t) => scrut_of(m.root);
        let dropped = StepperView.Model.drop_caches(stepper);
        check(
          bool,
          "the scrutinee's syntax is dropped",
          true,
          phys_equal(
            scrut_editor(dropped).editor.syntax,
            Lazy.force(CodeWithStatics.Model.stale_syntax),
          ),
        );
        let restored = scrut_editor(calculate_stepper(dropped));
        check(
          string,
          "and calculate rebuilds it",
          "7",
          CodeEditable.Model.to_string(restored),
        );
        check(
          bool,
          "with statics",
          false,
          Language.Id.Map.is_empty(restored.statics.info_map),
        );
      },
    ),
    test_case(
      "dropping a proof's caches reaches inside forall and induction steps",
      `Quick,
      () => {
        let goal =
          Haz3lcore.Parser.to_term(
            "fun x -> x + 1 == 1 + x",
            ~root=Language.Sort.Exp,
          )
          |> Option.value_exn;
        let calculate = calculate_stepper(~exp=goal);
        /* An action on the proof under the first forall step. A step of any
           other kind has its next step beside it, so the walk goes on there. */
        let rec under_forall =
                (s: StepperBase.step_model, a): StepperBase.step_action =>
          switch (s.step_kind, s.next_step) {
          | (ForallStep(_), _) => StepKindAction(ForallStep(InnerExp(a)))
          | (_, Some(next)) => NextStep(under_forall(next, a))
          | (_, None) => fail("expected a forall step")
          };
        let update = (a, m: StepperView.Model.t) =>
          StepperView.Update.update(~settings=Settings.Model.init, a, m).model
          |> calculate;
        let in_proof = (a, m: StepperView.Model.t) =>
          update(under_forall(m.root, a), m);
        let proof =
          calculate(StepperView.Model.init)
          |> update(AddForall)
          |> in_proof(AddInduction(None))
          |> in_proof(
               StepKindAction(
                 InductionStep(ScrutUpdate(Perform(Insert("x")))),
               ),
             )
          |> in_proof(StepKindAction(InductionStep(AddCase)))
          |> in_proof(
               StepKindAction(
                 InductionStep(
                   CaseUpdate(0, PatternUpdate(Perform(Insert("7")))),
                 ),
               ),
             );
        let dropped = StepperView.Model.drop_caches(proof);
        check(string, "proof kept", steps_of(proof), steps_of(dropped));
        check(bool, "caches before", false, caches_dropped(proof));
        check(bool, "no step keeps a cache", true, caches_dropped(dropped));
        let restored = calculate(dropped);
        check(
          string,
          "calculate rebuilds the same proof",
          steps_of(proof),
          steps_of(restored),
        );
        check(
          option(bool),
          "with the same verdict",
          StepperView.Model.get_validity(proof),
          StepperView.Model.get_validity(restored),
        );
      },
    ),
    test_case(
      "an old entry of a derivation holds no graded tree; calculate rebuilds it and the statics",
      `Quick,
      () => {
        let globals = Globals.Model.init();
        let spec =
          List.find_exn(
            ExerciseSettings.exercises,
            ~f=
              fun
              | Exercise.Derivation(_) => true
              | Code(_)
              | Theorem(_) => false,
          );
        let model: ExercisesMode.Model.t = {
          current: 0,
          exercises: [
            ExercisesMode.Model.exercise_of_spec(
              ~settings=globals.settings.core,
              ~instructor_mode=false,
              spec,
            ),
          ],
        };
        let slimmed =
          Editors.Model.map_editors(
            ~editor=History.slim_editor,
            ~cell=History.slim_cell(~drop_results=true),
            Exercises(model),
          );
        let calculated =
          ExercisesMode.Update.calculate(
            ~settings={
              ...globals.settings.core,
              dynamics: false,
            },
            ~autoprobe_mode=globals.settings.autoprobe_mode,
            ~is_edited=false,
            ~schedule_action=_ => (),
            in_mode(~exercises=Fn.id, slimmed),
          );
        let derivation = (m: ExercisesMode.Model.t) =>
          in_exercise(~derivation=Fn.id, List.hd_exn(m.exercises));
        let info_map =
          derivation(calculated).cells.setup.editor.statics.info_map;
        let graded = m => List.length(derivation(m).verified_tree);
        check(
          int,
          "the slimmed one holds no graded tree",
          0,
          graded(in_mode(~exercises=Fn.id, slimmed)),
        );
        check(
          int,
          "and calculate grades it again",
          graded(model),
          graded(calculated),
        );
        check(bool, "there is something to grade", true, graded(model) > 0);
        check(
          bool,
          "an unedited calculate fills the empty statics",
          false,
          Language.Id.Map.is_empty(info_map),
        );
      },
    ),
    test_case(
      "a restored editor gets statics while the typing debounce defers them",
      `Quick,
      () => {
        let calculate = (~settings, m: CodeWithStatics.Model.t) =>
          CodeWithStatics.Update.calculate(
            ~settings,
            ~is_edited=true,
            ~statics_mode=Defer,
            ~stitch=Fn.id,
            ~dynamics=Language.Dynamics.Map.empty,
            ~is_dynamic_term=false,
            m,
          );
        let m = apply(mk_model(), insert("1"));
        let settings = m.current.globals.settings.core;
        let slimmed = Page.Update.get_editor(History.slim(m.current));
        let restored = calculate(~settings, slimmed);
        check(
          bool,
          "statics are computed at once",
          false,
          Language.Id.Map.is_empty(restored.statics.info_map),
        );
        check(
          bool,
          "and deferred again once there are some",
          true,
          phys_equal(
            restored.statics.info_map,
            calculate(~settings, restored).statics.info_map,
          ),
        );
      },
    ),
    test_case(
      "undo and redo do not force a statics refresh",
      `Quick,
      () => {
        CodeWithStatics.StaticsDebounce.force_on_next := false;
        let m = apply(mk_model(), insert("1"));
        let m = apply(m, undo);
        check(
          bool,
          "after undo",
          false,
          CodeWithStatics.StaticsDebounce.force_on_next^,
        );
        let _ = apply(m, redo);
        check(
          bool,
          "after redo",
          false,
          CodeWithStatics.StaticsDebounce.force_on_next^,
        );
      },
    ),
    test_case(
      "the 250 steps are shared across slides and directions",
      `Quick,
      TestStore.with_clean_store(() => {
        let m = Test_SaveLeft.Law.start([]).page;
        let full = edits(m, 255);
        check(int, "stack stops at the cap", 250, undo_len(full));
        let undone = repeat(full, undo, 160);
        let other = apply(undone, Test_SaveLeft.slide(1));
        let branched = edits(other, 2);
        check(int, "new edits are both available", 92, undo_len(branched));
        check(
          int,
          "only the farthest two redos fell off",
          158,
          redo_len(branched),
        );
        let back = apply(branched, Test_SaveLeft.slide(0));
        check(
          string,
          "next redo still belongs to slide 0",
          text_of(apply(undone, redo)),
          text_of(apply(back, redo)),
        );
      }),
    ),
    test_case(
      "edit then undo restores the original state",
      `Quick,
      () => {
        let m0 = mk_model();
        let t0 = text_of(m0);
        let m1 = apply(m0, insert("1"));
        check(
          bool,
          "insert changed the program",
          true,
          !String.equal(text_of(m1), t0),
        );
        check(int, "edit pushed one undo entry", 1, undo_len(m1));
        let m2 = apply(m1, undo);
        check(string, "undo restores original text", t0, text_of(m2));
        /* entries drop derived state (see History.slim), so compare the
           editor state that undo is responsible for */
        check(
          bool,
          "undo restores the pre-edit editor state, chats and settings",
          true,
          same_parts(m2, m0),
        );
        check(int, "undo stack is empty again", 0, undo_len(m2));
        check(int, "undone edit moved to redo stack", 1, redo_len(m2));
      },
    ),
    test_case(
      "undo does not undo the undo",
      `Quick,
      () => {
        let m0 = mk_model();
        let t0 = text_of(m0);
        let m1 = apply(m0, insert("1"));
        let t1 = text_of(m1);
        let m2 = apply(m1, insert("2"));
        check(int, "two edits pushed two undo entries", 2, undo_len(m2));
        let m3 = apply(m2, undo);
        check(
          string,
          "first undo returns to the intermediate state",
          t1,
          text_of(m3),
        );
        /* If undo were itself historic, this second undo would bounce
         * forward to the post-"2" state instead of walking further back. */
        let m4 = apply(m3, undo);
        check(
          string,
          "second undo keeps walking back to the original",
          t0,
          text_of(m4),
        );
        check(int, "undo stack is empty", 0, undo_len(m4));
        check(int, "both edits are on the redo stack", 2, redo_len(m4));
      },
    ),
    test_case(
      "undo with no history is rejected and changes nothing",
      `Quick,
      () => {
        let m0 = mk_model();
        check(bool, "empty history", true, phys_equal(m0, apply(m0, undo)));
      },
    ),
    test_case(
      "redo restores the undone edit",
      `Quick,
      () => {
        let m0 = mk_model();
        let m1 = apply(m0, insert("1"));
        let t1 = text_of(m1);
        let m2 = apply(m1, undo);
        let m3 = apply(m2, redo);
        check(string, "redo restores the edited text", t1, text_of(m3));
        check(
          bool,
          "redo restores the post-edit editor state, chats and settings",
          true,
          same_parts(m3, m1),
        );
        check(int, "redo moved the entry back to undo", 1, undo_len(m3));
        check(int, "redo stack is empty again", 0, redo_len(m3));
        check(bool, "empty history", true, phys_equal(m3, apply(m3, redo)));
      },
    ),
    test_case(
      "a new edit clears the redo stack",
      `Quick,
      () => {
        let m0 = mk_model();
        let m1 = apply(m0, insert("1"));
        let m2 = apply(m1, undo);
        check(int, "undo left a redo entry", 1, redo_len(m2));
        let m3 = apply(m2, insert("2"));
        check(int, "new edit cleared the redo stack", 0, redo_len(m3));
        check(int, "new edit pushed an undo entry", 1, undo_len(m3));
      },
    ),
    test_case(
      "non-historic actions leave both stacks untouched",
      `Quick,
      () => {
        let m0 = mk_model();
        let m1 = apply(m0, insert("1"));
        let t1 = text_of(m1);
        let m2 = apply(m1, undo);
        /* Caret movement is not historic (Action.is_historic) */
        let m3 = apply(m2, move_right);
        check(int, "move did not push an undo entry", 0, undo_len(m3));
        check(int, "move preserved the redo stack", 1, redo_len(m3));
        let m4 = apply(m3, redo);
        check(
          string,
          "redo still works after a non-historic action",
          t1,
          text_of(m4),
        );
      },
    ),
    test_case(
      "after undoing a deletion, a new hole does not get the id of what is back",
      `Quick,
      () => {
        let act = (m, a: Haz3lcore.Action.t) =>
          apply(m, Globals(ActiveEditor(a)));
        let m =
          List.fold(
            [
              Haz3lcore.Action.Select(All),
              Insert("1"),
              Move(Local(Left, ByChar)),
              Insert("-"),
              Destruct(Local(Left, ByChar)),
            ],
            ~init=mk_model(),
            ~f=act,
          );
        let m =
          List.fold(
            [Haz3lcore.Action.Move(Local(Right, ByChar)), Insert("+")],
            ~init=apply(m, undo),
            ~f=act,
          );
        check(string, "program", "-1+?", text_of(m));
        check(
          int,
          "no two pieces have the same id",
          0,
          Page.Update.get_editor(m.current).editor.state.zipper
          |> Haz3lcore.Zipper.unselect_and_zip
          |> PieceIds.duplicate_ids,
        );
      },
    ),
    test_case(
      "agent settings are not undoable and survive undo and redo",
      `Quick,
      () => {
        let agent = (m: History.Model.t) => settings_of(m).agent_globals;
        let set_agent = (m, a) => apply(m, Globals(SetAgentGlobals(a)));
        let llm: Util.OpenRouter.AvailableLLMs.Model.llm_info = {
          id: "test/model",
          name: "Test",
          pricing: {
            prompt: "0",
            completion: "0",
          },
          context_length: None,
          supports_reasoning: false,
        };
        let edited = apply(mk_model(), insert("1"));
        let set =
          List.fold(
            ~init=apply(edited, undo),
            ~f=set_agent,
            [
              AgentGlobals.Update.SetAvailableLLMs([llm]),
              SetActiveLlm(llm),
              SetModelFilter("test"),
              SetOnlyFreeModels(true),
              SetReasoningEffort(Some(High)),
              SwitchInterface(AgentChatInterface),
              ToggleShowThinking,
              ToggleCollapseTopBar,
              CycleSessionMode,
            ],
          );
        check(int, "no undo entries", 0, undo_len(set));
        check(int, "edit still on redo stack", 1, redo_len(set));
        let same = (label, m) =>
          check(
            string,
            label,
            AgentGlobals.Model.show(agent(set)),
            AgentGlobals.Model.show(agent(m)),
          );
        let redone = apply(set, redo);
        check(string, "redo edit", text_of(edited), text_of(redone));
        same("redo keeps agent settings", redone);
        same("undo keeps agent settings", apply(redone, undo));
      },
    ),
    test_case(
      "undo and redo keep a chat title generated in between",
      `Quick,
      () => {
        let title = (m, id) =>
          ChatSystem.Utils.find_chat(id, scratchpad_of(m).agent.chat_system).
            title;
        let m = apply(mk_model(), insert("1"));
        let id = chat_id(m);
        let name = (m, title) =>
          apply(m, assistant(HandleChatNamingResponse(title, id)));
        let redone = apply(name(apply(m, undo), "Sum"), redo);
        check(string, "redo edit", text_of(m), text_of(redone));
        check(string, "redo keeps the title", "Sum", title(redone, id));
        let undone = apply(name(m, "Late"), undo);
        check(string, "undo keeps the title", "Late", title(undone, id));
      },
    ),
    title_case(
      "instructor code exercise renames are undoable",
      Ex_OddlyRecursive.exercise,
      ((title, module_name, prompt)) =>
        List.map(
          [
            CodeExerciseMode.Update.UpdateTitle(title),
            UpdateModuleName(module_name),
            UpdatePrompt(prompt),
          ],
          ~f=a =>
          Page.Update.Editors(Exercises(Exercise(Instructor(a))))
        ),
      Editors(Exercises(Exercise(Instructor(EditingTitle)))),
    ),
    title_case(
      "instructor derivation exercise renames are undoable",
      Ex_EvaluationDerivation.exercise,
      ((title, module_name, prompt)) =>
        List.map(
          [
            DerivationExerciseMode.Update.UpdateTitle(title),
            UpdateModuleName(module_name),
            UpdatePrompt(prompt),
          ],
          ~f=a =>
          Page.Update.Editors(Exercises(Derivation(Instructor(a))))
        ),
      Editors(Exercises(Derivation(Instructor(EditingTitle)))),
    ),
    title_case(
      "instructor theorem exercise renames are undoable",
      List.find_map_exn(
        ExerciseSettings.exercises,
        ~f=
          fun
          | Theorem(_) as spec => Some(spec)
          | Code(_)
          | Derivation(_) => None,
      ),
      ((title, module_name, prompt)) =>
        List.map(
          [
            TheoremExerciseMode.Update.UpdateTitle(title),
            UpdateModuleName(module_name),
            UpdatePrompt(prompt),
          ],
          ~f=a =>
          Page.Update.Editors(Exercises(TheoremExercise(Instructor(a))))
        ),
      Editors(Exercises(TheoremExercise(Instructor(EditingTitle)))),
    ),
    settings_law,
    test_case(
      "ExplainThis hover leaves undo and redo untouched",
      `Quick,
      () => {
        let m0 = mk_model();
        let t0 = text_of(m0);
        let m1 = apply(m0, insert("1"));
        let t1 = text_of(m1);
        let m2 = apply(apply(m1, hover), unset_hover);
        check(int, "hover pushed no undo entry", 1, undo_len(m2));
        let m3 = apply(m2, undo);
        check(string, "one undo reverts the edit", t0, text_of(m3));
        /* Mousing over the ExplainThis panel after an undo used to clear
           the redo stack ("Cannot redo"). */
        let m4 = apply(apply(m3, hover), unset_hover);
        check(int, "hover preserved the redo stack", 1, redo_len(m4));
        check(int, "hover pushed no undo entry", 0, undo_len(m4));
        let m5 = apply(m4, redo);
        check(string, "redo still works after hover", t1, text_of(m5));
      },
    ),
    test_case(
      "undo and redo stay on the current Probes lesson",
      `Quick,
      () => {
        module Probes = Test_TutorialProbeSettings;
        Probes.with_settings((_, _) => {
          let m = apply(mk_model(), set(SetAutoprobe(Caret)));
          let make_lesson = name =>
            TutorialsMode.Exercise.of_model(
              TutorialMode.Model.of_spec(
                ~settings=m.current.globals.settings.core,
                ~instructor_mode=false,
                Probes.lesson(name),
              ),
            );
          let m =
            with_editors(
              m,
              Tutorial({
                current: 0,
                exercises: [
                  make_lesson("Probes / Arithmetic and Holes"),
                  make_lesson("Probes / Bonus - Sample Colors"),
                  make_lesson("Basics / Holes"),
                ],
              }),
            );
          let auto = m => ref(settings_of(m).autoprobe_mode);
          let m = apply_with_scheduled(m, Start);
          let edited = apply_with_scheduled(m, insert("2"));
          let bonus =
            apply_with_scheduled(
              edited,
              Editors(Tutorial(SwitchExercise(1))),
            );
          Probes.check_settings("bonus", auto(bonus), All, Many, Hybrid);
          let still_bonus = apply_with_scheduled(bonus, undo);
          Probes.check_settings(
            "empty undo",
            auto(still_bonus),
            All,
            Many,
            Hybrid,
          );
          let visit = (m, i) =>
            apply_with_scheduled(m, Editors(Tutorial(SwitchExercise(i))));
          let basics = visit(still_bonus, 2);
          Probes.check_settings("leave", auto(basics), Caret, Many, Calls);
          let back = visit(basics, 0);
          let restored = apply_with_scheduled(back, undo);
          Probes.check_settings("undo", auto(restored), Off, Single, Simple);
          let away = visit(restored, 2);
          Probes.check_settings(
            "leave after undo",
            auto(away),
            Caret,
            Many,
            Calls,
          );
          let returned = visit(away, 0);
          check(int, "defaults preserve redo", 1, redo_len(returned));
          let redone = apply_with_scheduled(returned, redo);
          Probes.check_settings("redo", auto(redone), Off, Single, Simple);
          check(int, "defaults add no history", 1, undo_len(redone));
        });
      },
    ),
    test_case(
      "Shortcuts bindings follow the edit or reset that produced them",
      `Quick,
      () => {
        /* Start at the action scheduled by ConfigurationMode.perform_side_effect.
           The worker's delivery and cancellation are separate from history. */
        let first = [("Undo", Some("meta+z"))];
        let second = [("Undo", None)];
        let bindings = b => set(SetShortcutOverrides(b));
        let check_bindings = (label, expected, m) =>
          check(
            list(pair(string, option(string))),
            label,
            expected,
            settings_of(m).shortcut_overrides,
          );
        let m = mk_model();
        let config =
          with_editors(
            m,
            Config({
              current: 0,
              configs: [(Shortcuts, scratchpad_of(m).editor)],
            }),
          );
        let before =
          apply(
            apply(config, MakeActive(Configuration(Cell(MainEditor)))),
            bindings(first),
          );
        List.iter(
          [insert("1"), Editors(Configuration(ResetCurrent))],
          ~f=action => {
            let after = apply(apply(before, action), bindings(second));
            check(int, "one edit", 1, undo_len(after));
            check_bindings("after", second, after);
            let undone = apply(after, undo);
            check_bindings("undo", first, undone);
            check_bindings("redo", second, apply(undone, redo));
          },
        );
      },
    ),
    test_case(
      "settings persistence drops a hovered id and retains Highlight All",
      `Quick,
      TestStore.with_clean_store(() => {
        let hovered = settings_of(apply(mk_model(), hover));
        let saved = Settings.Store.serialize(hovered);
        check(
          string,
          "no hover id serialized",
          Settings.Store.serialize(Settings.Model.init),
          saved,
        );
        let read = blob => {
          Settings.Store.import(blob);
          Settings.Store.load().explainThis.highlight;
        };
        let all =
          apply(mk_model(), set(ExplainThis(SetHighlight(Toggle))));
        check_highlight(
          "All persists",
          All,
          read(Settings.Store.serialize(settings_of(all))),
        );
      }),
    ),
    test_case(
      "a live hover cannot follow undo or redo to another slide",
      `Quick,
      () => {
        let highlight = m => settings_of(m).explainThis.highlight;
        let id = Haz3lcore.Id.mk();
        let hover = set(ExplainThis(SetHighlight(Hover(id))));
        let m =
          apply(apply(mk_model(), Editors(Scratch(AddSlide))), hover);
        check_highlight("hover active on new slide", One(id), highlight(m));
        let restored = apply(m, undo);
        check_highlight(
          "undo cleared hover",
          NoHighlight,
          highlight(restored),
        );
        let redone = apply(apply(restored, hover), redo);
        check_highlight(
          "redo cleared hover",
          NoHighlight,
          highlight(redone),
        );
        let all = apply(redone, set(ExplainThis(SetHighlight(Toggle))));
        check_highlight(
          "undo preserves Highlight All",
          All,
          highlight(apply(all, undo)),
        );
      },
    ),
    test_case(
      "undo does not restore a stale hover highlight",
      `Quick,
      () => {
        /* The snapshot an edit pushes holds the hover state of that moment;
           no mouseleave fires after undo, so it must not be restored. */
        let m0 = mk_model();
        let m1 = apply(apply(m0, hover), insert("1"));
        let m2 = apply(m1, unset_hover);
        let m3 = apply(m2, undo);
        check(
          bool,
          "highlight stays cleared after undo",
          true,
          switch (m3.current.globals.settings.explainThis.highlight) {
          | NoHighlight => true
          | One(_)
          | All => false
          },
        );
      },
    ),
    test_case(
      "hover, sidebar and sticky flags survive History.Update",
      `Quick,
      () => {
        let flags = (a: Page.Update.t) =>
          History.Update.update(
            ~import_log=_ => (),
            ~get_log_and=_ => (),
            ~schedule_action=_ => (),
            a,
            mk_model(),
          );
        let h = flags(hover);
        check(bool, "hover not historic", false, h.historic);
        check(bool, "hover not an edit", false, h.is_edit);
        check(bool, "hover not logged", false, h.logged);
        let s = flags(set(Sidebar(ToggleShow)));
        check(bool, "sidebar not historic", false, s.historic);
        check(bool, "sidebar autosaved", true, s.is_edit);
        check(bool, "sidebar logged", true, s.logged);
        /* SampleStickyInPlace stays an edit so the probe views re-render */
        let k = flags(set(SampleStickyInPlace));
        ignore(flags(set(SampleStickyInPlace)));
        check(bool, "sticky not historic", false, k.historic);
        check(bool, "sticky is an edit", true, k.is_edit);
      },
    ),
    test_case(
      "re-sending the current shortcut overrides is quiet",
      `Quick,
      () => {
        let overrides = [("Undo", None), ("Redo", Some("meta+y"))];
        let first =
          settings_update(
            ~action=SetShortcutOverrides(overrides),
            ~settings=Settings.Model.init,
          );
        check(bool, "first send is an edit", true, first.is_edit);
        check(bool, "first send is not historic", false, first.historic);
        let again =
          settings_update(
            ~action=SetShortcutOverrides(overrides),
            ~settings=first.model,
          );
        check(bool, "re-send is not an edit", false, again.is_edit);
        check(bool, "re-send is not logged", false, again.logged);
        check(bool, "re-send is not historic", false, again.historic);
        check(
          bool,
          "re-send returns the same settings record",
          true,
          phys_equal(again.model, first.model),
        );
        let changed =
          settings_update(
            ~action=SetShortcutOverrides([("Undo", Some("meta+z"))]),
            ~settings=first.model,
          );
        check(bool, "a change is an edit", true, changed.is_edit);
      },
    ),
    test_case(
      "undo and redo keep explanation choices",
      `Quick,
      () => {
        let check_kept = (label, m: History.Model.t) => {
          check(
            bool,
            label ++ " keeps the open explanation menu",
            true,
            m.current.explain_this.specificity_open,
          );
        };
        let m =
          apply(
            apply(mk_model(), insert("1")),
            ExplainThis(SpecificityOpen(true)),
          );
        let undone = apply(m, undo);
        check_kept("undo", undone);
        check_kept("redo", apply(undone, redo));
      },
    ),
    test_case(
      "undo never recreates a deleted chat",
      `Quick,
      () => {
        let blank = mk_model();
        let edited = apply(blank, insert("1"));
        let old = chat_id(edited);
        let chat = action => assistant(ChatSystemAction(action));
        let new_chat = apply(edited, chat(NewChat("system", "notes")));
        let deleted = apply(new_chat, chat(DeleteChat(old)));
        let undone = apply(deleted, undo);
        check(string, "program undone", text_of(blank), text_of(undone));
        List.iter(
          [undone, apply(undone, redo)],
          ~f=page => {
            let chats = scratchpad_of(page).agent.chat_system;
            check(
              bool,
              "deleted",
              false,
              Haz3lcore.Id.Map.mem(chats.chat_map, old),
            );
            check(
              bool,
              "new chat",
              true,
              Haz3lcore.Id.equal(chat_id(new_chat), chats.current),
            );
          },
        );
      },
    ),
    test_case(
      "Stop still blocks a queued tool edit after a round trip through Configuration",
      `Quick,
      TestStore.with_clean_store(() => {
        Test_SidebarDefaults.small_config();
        let waiting = Test_SaveLeft.busy(mk_model());
        let id = chat_id(waiting);
        let edit: Util.OpenRouter.Reply.Model.tool_call = {
          id: "cancelled",
          name: "insert_after",
          args: `Assoc([("code", `String("2"))]),
        };
        let stopped = apply(waiting, assistant(StopAgenticLoop));
        let config = apply(stopped, Editors(SwitchMode(Config)));
        let back =
          apply(apply(config, undo), Editors(SwitchMode(Scratch)));
        let late = assistant(llm_reply(~tool_calls=[edit], "late", id));
        check(
          int,
          "delivery in Configuration",
          0,
          undo_len(apply(config, late)),
        );
        let after = apply(back, late);
        check(string, "still empty", text_of(waiting), text_of(after));
        check(
          list(string),
          "still cancelled",
          transcript(stopped, id),
          transcript(after, id),
        );
        check(int, "no mode step", 0, redo_len(after));
        let fresh = Test_SaveLeft.busy(~seq=2, back);
        let still_waiting = apply(fresh, late);
        check(
          bool,
          "no effect on the next request",
          true,
          same_parts(fresh, still_waiting),
        );
      }),
    ),
    test_case(
      "an answer delivered on B leaves neither B nor A waiting",
      `Quick,
      TestStore.with_clean_store(() => {
        let a = Test_SaveLeft.busy(mk_model());
        let id = chat_id(a);
        let b = apply(a, Editors(Scratch(AddSlide)));
        let late = apply(b, assistant(llm_reply("late", id)));
        let back = apply(late, undo);
        check(
          bool,
          "back on A",
          true,
          Haz3lcore.Id.equal(id, chat_id(back)),
        );
        List.iter(
          [late, back],
          ~f=m => {
            check(
              bool,
              "idle",
              true,
              Option.is_none(scratchpad_of(m).agent.awaiting_response),
            );
            check(bool, "discarded", false, says(m, chat_id(m), "late"));
          },
        );
      }),
    ),
    test_case(
      "a retry from before departure cannot replace the next request",
      `Quick,
      TestStore.with_clean_store(() => {
        module Js = Js_of_ocaml.Js;
        let first = Test_SaveLeft.busy(mk_model());
        let id = chat_id(first);
        let timer = ref(None);
        let delay =
          Js.wrap_callback((callback, _) => {
            timer := Some(callback);
            1;
          });
        let retry = ref(None);
        let error = assistant(RetryApiError(id, 0, 1));
        let waiting =
          FakePage.with_props(
            FakePage.window, [("setTimeout", Js.Unsafe.inject(delay))], () =>
            apply_scheduling(
              ~schedule_action=a => retry := Some(a),
              first,
              error,
            )
          );
        let back = apply(apply(waiting, Editors(Scratch(AddSlide))), undo);
        check(
          bool,
          "same chat after undo",
          true,
          Haz3lcore.Id.equal(id, chat_id(back)),
        );
        let second = Test_SaveLeft.busy(~seq=2, back);
        let () = Js.Unsafe.fun_call(Option.value_exn(timer^), [||]);
        let stale = Option.value_exn(retry^);
        let current = apply(waiting, stale);
        check(
          bool,
          "current retry handled",
          true,
          Option.is_none(scratchpad_of(current).agent.awaiting_response),
        );
        List.iter(
          [stale, error, assistant(RetryEmptyResponse(id, 0, 1))],
          ~f=a => {
            let after = apply(second, a);
            check(bool, "request 2 intact", true, same_parts(second, after));
          },
        );
      }),
    ),
    test_case(
      "a message queued before departure goes first after undo",
      `Quick,
      TestStore.with_clean_store(() => {
        let a = Test_SaveLeft.busy(mk_model());
        let id = chat_id(a);
        let send = text =>
          assistant(SendMessage(Message.Utils.mk_user_message(text), id));
        let queued = apply(a, send("first"));
        let back = apply(apply(queued, Editors(Scratch(AddSlide))), undo);
        let sent = apply(back, send("second"));
        let queue = m =>
          ChatSystem.Utils.find_chat(id, scratchpad_of(m).agent.chat_system).
            pending_send_queue;
        check(bool, "first sent", true, says(sent, id, "first"));
        check(bool, "second waits", false, says(sent, id, "second"));
        check(list(string), "queue order", ["second"], queue(sent));
        let drained = apply_with_scheduled(sent, assistant(StopAgenticLoop));
        check(bool, "second sent", true, says(drained, id, "second"));
        check(list(string), "queue drained", [], queue(drained));
      }),
    ),
    test_case(
      "undo and redo restore the timeline preview with the program",
      `Quick,
      () => {
        let original = apply(mk_model(), insert("1"));
        let viewing = apply(original, preview(0, "2"));
        let back = apply(viewing, undo);
        check(string, "original program", "1", text_of(back));
        let agent = scratchpad_of(back).agent;
        check(
          bool,
          "no restore button",
          true,
          Option.is_none(agent.restore_editor_state),
        );
        check(
          option(int),
          "no active node",
          None,
          agent.active_timeline_node,
        );
        let again = apply(back, redo);
        check(string, "preview", "2", text_of(again));
        let restored = apply(again, assistant(RestoreOriginal));
        let revisited = apply(restored, undo);
        check(
          option(int),
          "active node",
          Some(0),
          scratchpad_of(revisited).agent.active_timeline_node,
        );
        check(
          string,
          "restore still works",
          "1",
          text_of(apply(revisited, assistant(RestoreOriginal))),
        );
      },
    ),
    test_case(
      "an edit by the assistant is undoable",
      `Quick,
      () => {
        let m = Test_SaveLeft.busy(apply(mk_model(), insert("1")));
        let id = chat_id(m);
        /* at the program's end, so that no statics are needed for a path */
        let edit: Util.OpenRouter.Reply.Model.tool_call = {
          id: "call-1",
          name: "insert_after",
          args: `Assoc([("code", `String("+ 2"))]),
        };
        let edited =
          apply(
            m,
            assistant(llm_reply(~tool_calls=[edit], "Changing it", id)),
          );
        check(
          bool,
          "edited",
          true,
          !String.equal(text_of(edited), text_of(m)),
        );
        check(int, "one undo entry", undo_len(m) + 1, undo_len(edited));
        let undone = apply(edited, undo);
        check(string, "undone", text_of(m), text_of(undone));
        check(bool, "reply kept", true, says(undone, id, "Changing it"));
        check(
          string,
          "redone",
          text_of(edited),
          text_of(apply(undone, redo)),
        );
      },
    ),
    test_case(
      "the assistant's other actions take no undo step and keep redo",
      `Quick,
      () => {
        let idle = apply(apply(mk_model(), insert("1")), undo);
        let id = chat_id(idle);
        let waiting = Test_SaveLeft.busy(idle);
        List.iter(
          ~f=
            ((label, before, a)) => {
              let after = apply_with_scheduled(before, assistant(a));
              check(
                bool,
                label ++ ": delivered",
                false,
                phys_equal(
                  scratchpad_of(before).agent.chat_system,
                  scratchpad_of(after).agent.chat_system,
                ),
              );
              check(int, label ++ ": no undo entry", 0, undo_len(after));
              check(int, label ++ ": redo kept", 1, redo_len(after));
            },
          [
            ("help", idle, Agent.Update.Action.RunSlashCommandHelp(id)),
            ("cost", idle, RunSlashCommandCost(id)),
            ("key", idle, RunSlashCommandShowKey(id)),
            ("credits", idle, RunSlashCommandFetchCredits(id)),
            ("usage", idle, RunSlashCommandFetchUsage(id)),
            ("reply", waiting, llm_reply("Hello", id)),
            ("title", idle, HandleChatNamingResponse("Sum", id)),
            (
              "error",
              waiting,
              ApiErrorResponse(
                id,
                Message.Utils.mk_api_failure_message("down"),
                MainRequest(1),
              ),
            ),
            (
              "command output",
              idle,
              AppendSlashCommandOutput(id, Notice("done")),
            ),
            (
              "send",
              idle,
              SendMessage(Message.Utils.mk_user_message("hi"), id),
            ),
            (
              "new chat",
              idle,
              ChatSystemAction(NewChat("system", "notes")),
            ),
            ("delete chat", idle, ChatSystemAction(DeleteChat(id))),
          ],
        );
      },
    ),
    test_case(
      "an import that leaves a Probes lesson keeps the imported auto-probe",
      `Quick,
      () => {
        module Probes = Test_TutorialProbeSettings;
        TestStore.with_clean_store(
          () =>
            Probes.with_settings((_, _) => {
              let json = Test_LivePage.export(Off);
              Editors.StoreMode.save(Scratch);
              let m = apply(mk_model(), set(SetAutoprobe(All)));
              let lesson =
                TutorialMode.Model.of_spec(
                  ~settings=settings_of(m).core,
                  ~instructor_mode=false,
                  Probes.lesson("Probes / Arithmetic and Holes"),
                );
              let in_lesson =
                apply_with_scheduled(
                  with_editors(
                    m,
                    Tutorial({
                      current: 0,
                      exercises: [TutorialsMode.Exercise.of_model(lesson)],
                    }),
                  ),
                  Start,
                );
              let imported =
                apply_with_scheduled(
                  in_lesson,
                  Globals(FinishImportAll(Some(json))),
                );
              check(
                bool,
                "imported",
                true,
                Haz3lcore.AutoProbe.equal(
                  settings_of(imported).autoprobe_mode,
                  Off,
                ),
              );
            }),
          (),
        );
      },
    ),
    test_case(
      "undo after pasting over part of a word restores the word",
      `Quick,
      () => {
        let act = (a: Haz3lcore.Action.t): Page.Update.t =>
          Globals(ActiveEditor(a));
        let m0 = mk_model();
        let m1 = apply(m0, act(Select(All)));
        let m2 = apply(m1, act(Paste("let foobar = 1 in foobar")));
        let t2 = text_of(m2);
        check(string, "program pasted", "let foobar = 1 in foobar", t2);
        let n2 = undo_len(m2);
        /* caret after `foo`, then Shift+Right three times selects `bar` */
        let left = act(Move(Local(Left, ByChar)));
        let sel_right = act(Select(Resize(Local(Right, ByChar))));
        let m3 =
          List.fold(
            [left, left, left, sel_right, sel_right, sel_right],
            ~init=m2,
            ~f=apply,
          );
        let m4 = apply(m3, act(Paste("baz")));
        check(
          string,
          "only the selected characters are replaced",
          "let foobar = 1 in foobaz",
          text_of(m4),
        );
        check(int, "the paste is one undo entry", n2 + 1, undo_len(m4));
        let m5 = apply(m4, undo);
        check(string, "undo restores the word", t2, text_of(m5));
        let m6 = apply(m5, redo);
        check(
          string,
          "redo pastes again",
          "let foobar = 1 in foobaz",
          text_of(m6),
        );
      },
    ),
    test_case(
      "unpinning is an undo step, and undoing it re-pins without touching the code",
      `Quick,
      () => {
        let m1 = apply(mk_model(), insert("1"));
        let t1 = text_of(m1);
        let m2 = apply(m1, pin);
        check(bool, "pinned", true, pinned(m2));
        check(int, "pinning pushed an entry", 2, undo_len(m2));
        let m3 = apply(m2, focus_action(Reset));
        check(bool, "unpinned", false, pinned(m3));
        check(int, "unpinning pushed an entry", 3, undo_len(m3));
        let m4 = apply(m3, undo);
        check(
          bool,
          "undo restores the pin and the focus that came with it",
          true,
          Language.Sample.Focus.equal(focus_of(m4), focus_of(m2)),
        );
        check(string, "and leaves the code alone", t1, text_of(m4));
        let m5 = apply(m4, redo);
        check(bool, "redo unpins again", false, pinned(m5));
        check(string, "still leaving the code alone", t1, text_of(m5));
      },
    ),
    test_case(
      "re-pinning to a different call is an undo step; undo restores the first pin",
      `Quick,
      () => {
        let m1 = apply(mk_model(), insert("1"));
        let other: Language.CallStack.t = [
          {
            id: Haz3lcore.Id.mk(),
            name: Some("g"),
            fn_def_id: None,
          },
        ];
        let m2 = apply(m1, pin);
        let m3 = apply(m2, focus_action(TogglePin(other)));
        check(int, "re-pin pushed an entry", 3, undo_len(m3));
        check(
          bool,
          "pin changed",
          false,
          Language.Sample.Focus.equal(focus_of(m3), focus_of(m2)),
        );
        let m4 = apply(m3, undo);
        check(
          bool,
          "undo restores the first pin",
          true,
          Language.Sample.Focus.equal(focus_of(m4), focus_of(m2)),
        );
        check(
          string,
          "and leaves the code alone",
          text_of(m1),
          text_of(m4),
        );
      },
    ),
    test_case(
      "Capture while pinned is a real focus move but not an undo step",
      `Quick,
      () => {
        let m1 = apply(mk_model(), insert("1"));
        let m2 = apply(m1, pin);
        let capture: Language.Sample.Capture.t = {
          probe_id: Haz3lcore.Id.mk(),
          time: 1.0,
          seq: 7,
          call_stack,
          step_start: 0,
          step_end: 1,
        };
        let m3 = apply(m2, focus_action(Capture(capture, None)));
        check(
          bool,
          "focus changed",
          false,
          Language.Sample.Focus.equal(focus_of(m3), focus_of(m2)),
        );
        check(bool, "still pinned", true, pinned(m3));
        check(int, "pushed nothing", undo_len(m2), undo_len(m3));
      },
    ),
    test_case(
      "pin via Probe(Pin) then Reset: undo twice unpins and leaves the code alone",
      `Quick,
      () => {
        let m1 = apply(mk_model(), insert("1"));
        let m2 =
          apply(
            m1,
            Globals(
              ActiveEditor(Probe(Pin(call_stack, Haz3lcore.Id.mk()))),
            ),
          );
        check(bool, "pinned", true, pinned(m2));
        let m3 = apply(m2, focus_action(Reset));
        check(bool, "unpinned", false, pinned(m3));
        let m4 = apply(m3, undo);
        check(bool, "first undo re-pins", true, pinned(m4));
        let m5 = apply(m4, undo);
        check(bool, "second undo unpins", false, pinned(m5));
        check(string, "code untouched", text_of(m1), text_of(m5));
      },
    ),
    test_case(
      "undo after pinning unpins; focus moves are not undo steps",
      `Quick,
      () => {
        let m1 = apply(mk_model(), insert("1"));
        let t1 = text_of(m1);
        let m2 = apply(m1, focus_action(SetIndex(0)));
        let m3 = apply(m2, focus_action(Reset));
        check(int, "focus moves pushed nothing", 1, undo_len(m3));
        let m4 = apply(m3, pin);
        let m5 = apply(m4, undo);
        check(bool, "undo unpins", false, pinned(m5));
        check(string, "and leaves the code alone", t1, text_of(m5));
      },
    ),
    test_case(
      "probe actions that only change global settings are not undo steps",
      `Quick,
      () => {
        let m1 = with_probe();
        let n = undo_len(m1);
        let m2 = apply(m1, probe_local(m1, ChangeLength(0, 40)));
        let m3 = apply(m2, probe_local(m2, ToggleWindowMode));
        let m4 = apply(m3, probe_local(m3, ResetSettings));
        check(int, "pushed nothing", n, undo_len(m4));
      },
    ),
    test_case(
      "Shift+Esc to unpin leaves one undo step, which re-pins",
      `Quick,
      () => {
        let m1 = with_probe();
        let m2 = apply(m1, pin);
        /* the Shift+Esc handler's two dispatches */
        let m3 = apply(m2, probe_local(m2, ResetSettings));
        let m4 = apply(m3, focus_action(Reset));
        check(bool, "unpinned", false, pinned(m4));
        check(int, "one step", undo_len(m2) + 1, undo_len(m4));
        check(bool, "one undo re-pins", true, pinned(apply(m4, undo)));
      },
    ),
    test_case(
      "a probe action that changes the probe is an undo step",
      `Quick,
      () => {
        let m1 = with_probe();
        let m2 = apply(m1, probe_local(m1, ToggleAutoRich));
        check(int, "pushed an entry", undo_len(m1) + 1, undo_len(m2));
        check(
          string,
          "undo restores the probe",
          probe_model(m1),
          probe_model(apply(m2, undo)),
        );
      },
    ),
    test_case(
      "SetModel on an ephemeral probe is an undo step only if it changes the probe",
      `Quick,
      () => {
        let m1 = with_probe();
        let changed = probe_updated(m1, ToggleAutoRich);
        let before = Page.Update.get_editor(m1.current);
        let z = before.editor.state.zipper;
        /* turn the manual probe into an ephemeral (auto-probe) one */
        let (id, entry) = List.hd_exn(z.refractors.manuals);
        let zipper = {
          ...z,
          refractors: {
            ...z.refractors,
            manuals: [],
            multis: {
              ...z.refractors.multis,
              ephemerals: Haz3lcore.Id.Map.singleton(id, entry),
            },
          },
        };
        let before = {
          ...before,
          editor: {
            ...before.editor,
            state: {
              ...before.editor.state,
              zipper,
            },
          },
        };
        check(
          bool,
          "same model: no step",
          false,
          model_step_historic(before, Probe, entry.model),
        );
        check(
          bool,
          "changed model: a step",
          true,
          model_step_historic(before, Probe, changed),
        );
      },
    ),
    test_case(
      "SetModel on a syntax projector is an undo step only if it changes the model",
      `Quick,
      () => {
        /* recalculate so the syntax cache sees the new projector */
        let m1 =
          apply(
            apply(mk_model(), insert("1")),
            Globals(ActiveEditor(Project(SetIndicated(Specific(Fold))))),
          )
          |> History.Update.calculate(
               ~schedule_action=_ => (),
               ~is_edited=true,
               ~dynamics=false,
             );
        let before = Page.Update.get_editor(m1.current);
        let id = List.hd_exn(before.editor.syntax.projector_list);
        let model =
          Haz3lcore.Id.Map.find_exn(before.editor.syntax.projectors, id).
            model;
        check(
          bool,
          "same model: no step",
          false,
          model_step_historic(before, Fold, model),
        );
        check(
          bool,
          "changed model: a step",
          true,
          model_step_historic(before, Fold, model ++ " "),
        );
      },
    ),
    test_case(
      "redo after returning to Scratch replaces only its own worker request",
      `Quick,
      TestStore.with_clean_store(() => {
        let (i, names) = Editors.Store.doc_defaults();
        TestStore.save_code_slide("doc", List.nth_exn(names, i), "1");
        let calculate =
          History.Update.calculate(
            ~schedule_action=_ => (),
            ~is_edited=false,
            ~dynamics=true,
          );
        let request_id = () =>
          Option.value_exn(WorkerClient.latest_request^).request.request_id;
        Exn.protect(
          ~finally=WorkerClient.cancel,
          ~f=() => {
            let initial = mk_model();
            let edited = calculate(apply(initial, insert("7")));
            let scratch = request_id();
            let docs =
              apply(
                apply(edited, undo),
                Editors(SwitchMode(Documentation)),
              )
              |> calculate;
            let documentation = request_id();
            check(bool, "different requests", true, scratch != documentation);
            let still_docs = apply(docs, redo);
            check(
              int,
              "empty redo leaves the current request",
              documentation,
              request_id(),
            );
            let reopened =
              apply(still_docs, Editors(SwitchMode(Scratch))) |> calculate;
            check(
              string,
              "before redo",
              text_of(initial),
              text_of(reopened),
            );
            let pending = request_id();
            let redone = apply(reopened, redo);
            check(
              bool,
              "drop the outgoing Scratch request too",
              true,
              Option.is_none(WorkerClient.latest_request^),
            );
            check(string, "redone code", "7", text_of(redone));
            let restored = calculate(redone);
            let resumed = request_id();
            check(bool, "new request for Scratch", true, resumed != pending);
            let _ = calculate(restored);
            check(int, "one request", resumed, request_id());
          },
        );
      }),
    ),
    test_case(
      "mode navigation preserves undo and redo in both directions",
      `Slow,
      TestStore.with_clean_store(() => {
        let initial = mk_model();
        let first = apply(initial, insert("1"));
        let second = apply(first, insert("2"));
        let before = apply(second, undo);
        check(string, "one edit remains", text_of(first), text_of(before));

        /* Navigation leaves the same edits reachable in both directions. */
        let navigate = (from: History.Model.t, action) => {
          let after = apply(from, Editors(action));
          let key = (m: History.Model.t) =>
            Editors.Model.editor_key(m.current.editors);
          let name = key(from) ++ " to " ++ key(after);
          check(
            bool,
            name ++ " changed editor",
            false,
            String.equal(key(from), key(after)),
          );
          check(int, name ++ " undo depth", 1, undo_len(after));
          check(int, name ++ " redo depth", 1, redo_len(after));
          let check_page = (direction, expected, actual) => {
            check(
              string,
              name ++ direction ++ " editor",
              key(expected),
              key(actual),
            );
            check(
              string,
              name ++ direction ++ " text",
              text_of(expected),
              text_of(actual),
            );
          };
          let undone = apply(after, undo);
          let redone = apply(after, redo);
          if (String.equal(key(after), key(first))) {
            check_page(" undo", initial, undone);
            check_page(" redo", second, redone);
            check_page(" undo then redo", first, apply(undone, redo));
            check_page(" redo then undo", first, apply(redone, undo));
          } else {
            check_page(" empty undo", after, undone);
            check_page(" empty redo", after, redone);
          };
          after;
        };
        List.fold(
          [
            Editors.Update.SwitchMode(Documentation),
            SwitchMode(Tutorial),
            SwitchMode(Exercises),
            SwitchMode(Config),
            SwitchMode(Scratch),
            ShowConfig(ColorScheme),
            ShowConfig(Shortcuts),
            SwitchMode(Scratch),
          ],
          ~init=before,
          ~f=navigate,
        )
        |> ignore;
      }),
    ),
    test_case(
      "opening a documentation slide is not undoable",
      `Quick,
      TestStore.with_clean_store(() => {
        let docs = snd(Editors.Store.doc_defaults());
        List.iteri(List.take(docs, 2), ~f=(i, name) =>
          TestStore.save_code_slide("doc", name, Int.to_string(i))
        );
        let m0 = mk_model();
        let m1 = apply(m0, Editors(SwitchMode(Documentation)));
        let m2 = apply(m1, Editors(Scratch(SwitchSlide(1))));
        check(string, "second documentation slide", "1", text_of(m2));
        check(int, "opening it pushed no undo entry", 0, undo_len(m2));
        check(
          bool,
          "empty undo leaves Documentation alone",
          true,
          phys_equal(m2, apply(m2, undo)),
        );
      }),
    ),
    test_case(
      "importing one program clears both directions for just its slide",
      `Quick,
      TestStore.with_clean_store(() => {
        let one = Test_SaveLeft.Law.start([]).page;
        let two = apply(edits(one, 1), Test_SaveLeft.slide(1));
        let before = apply(edits(two, 2), undo);
        let data =
          CellEditor.Model.from_persistent_zipper(
            ~root=Exp,
            Haz3lcore.PersistentZipper.of_slide_text("77"),
          )
          |> CellEditor.Model.sexp_of_persistent
          |> Sexplib.Sexp.to_string;
        let replace = data =>
          Editors.Update.Scratch(FinishImportScratchpad(data));
        let cancelled = apply(before, Editors(replace(None)));
        check(int, "cancel keeps redo", 1, redo_len(cancelled));
        let after = apply(cancelled, Editors(replace(Some(data))));
        check(string, "replacement", "77", text_of(after));
        check(bool, "no undo", true, phys_equal(after, apply(after, undo)));
        check(bool, "no redo", true, phys_equal(after, apply(after, redo)));
        let back = apply(after, Test_SaveLeft.slide(0));
        check(
          string,
          "other slide still undoable",
          text_of(one),
          text_of(apply(back, undo)),
        );
      }),
    ),
    test_case(
      "cancelled and unchanged slide names leave redo available",
      `Quick,
      TestStore.with_clean_store(() => {
        let open_ = Test_SaveLeft.Law.start([]).page;
        let edited = apply(open_, insert("7"));
        let before = apply(edited, undo);
        let unchanged = action => {
          let after = apply(before, Editors(Scratch(action)));
          check(int, "no new step", 0, undo_len(after));
          check(
            string,
            "redo works",
            text_of(edited),
            text_of(apply(after, redo)),
          );
        };
        Test_SaveLeft.answering(["One"], () => unchanged(RenameSlide));
        let cancel =
          Js_of_ocaml.Js.(Unsafe.inject(wrap_callback((_, _) => null)));
        FakePage.with_props(
          FakePage.window,
          [("prompt", cancel)],
          () => {
            unchanged(AddSlide);
            unchanged(AddDrvSlide);
            unchanged(RenameSlide);
          },
        );
      }),
    ),
  ]
  @ preview_law,
);
