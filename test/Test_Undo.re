open Alcotest;
open Web;

/* Integration tests for the page-level undo/redo mechanics in History.re.
 * These drive History.Update.update with real page actions, the same code
 * path the UI uses (Globals(ActiveEditor(_)) for edits, Globals(Undo/Redo)
 * for history navigation). */

let mk_model = (~autoprobe=?, ~tail_probe=true, ()): History.Model.t => {
  let globals = Globals.Model.init();
  let globals = {
    ...globals,
    settings: {
      ...globals.settings,
      autoprobe_mode:
        Option.value(autoprobe, ~default=globals.settings.autoprobe_mode),
      tail_probe,
    },
  };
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

let update = (model: History.Model.t, action: Page.Update.t) =>
  History.Update.update(
    ~import_log=_ => (),
    ~get_log_and=_ => (),
    ~schedule_action=_ => (),
    action,
    model,
  );

let apply = (model, action) => update(model, action).model;

let rec apply_with_scheduled =
        (model: History.Model.t, action: Page.Update.t): History.Model.t => {
  let queued = ref([]);
  let updated =
    History.Update.update(
      ~import_log=_ => (),
      ~get_log_and=_ => (),
      ~schedule_action=a => queued := queued^ @ [a],
      action,
      model,
    );
  List.fold(~init=updated.model, ~f=apply_with_scheduled, queued^);
};

let calculate_with_scheduled =
    (~is_edited=false, model: History.Model.t): History.Model.t => {
  let queued = ref([]);
  let calculated =
    History.Update.calculate(
      ~schedule_action=a => queued := queued^ @ [a],
      ~is_edited,
      ~dynamics=false,
      model,
    );
  List.fold(~init=calculated, ~f=apply_with_scheduled, queued^);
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

let shortcuts_value = (binding: Language.BuiltinsADT.Shortcut.binding) =>
  Language.IdTagged.FreshGrammar.Exp.(
    tuple_entries([
      labeled(
        "Edit",
        tuple_entries([
          labeled(
            "Undo",
            Language.BuiltinsADT.Shortcut.exp_of_binding(binding),
          ),
        ]),
      ),
    ])
  );

/* Stubs only the worker's transport, so that a test decides when each reply
   arrives. `step` runs an action as Main.apply does (update, calculate, then
   whatever was scheduled); `reply(m, id, value)` answers request `id`, which
   does nothing if the request was superseded or canceled. */
let with_stub_worker = f => {
  let saved = WorkerClient.worker_ref^;
  module Js = Js_of_ocaml.Js;
  WorkerClient.worker_ref :=
    Some(
      Js.Unsafe.obj([|
        ("postMessage", Js.Unsafe.inject(Js.wrap_callback(_ => ()))),
      |]),
    );
  let queue = ref([]);
  let schedule_action = a => queue := queue^ @ [a];
  let rec step = (m: History.Model.t, action: Page.Update.t): History.Model.t => {
    let updated =
      History.Update.update(
        ~import_log=_ => (),
        ~get_log_and=_ => (),
        ~schedule_action,
        action,
        m,
      );
    CodeWithStatics.StaticsDebounce.force_on_next := true;
    History.Update.calculate(
      ~schedule_action,
      ~is_edited=updated.is_edit,
      ~dynamics=true,
      updated.model,
    )
    |> drain;
  }
  and drain = m =>
    switch (queue^) {
    | [] => m
    | [action, ...rest] =>
      queue := rest;
      step(m, action);
    };
  let reply = (m, id, value) => {
    WorkerClient.with_latest(
      id,
      latest => {
        WorkerClient.latest_request := None;
        latest.callbacks.on_result(
          ~value_answer=None,
          List.map(latest.request.batch, ~f=((key, _)) =>
            (key, Ok((value, Language.EvaluatorState.empty)))
          ),
        );
      },
    );
    drain(m);
  };
  Exn.protect(
    ~finally=
      () => {
        WorkerClient.cancel();
        WorkerClient.worker_ref := saved;
      },
    ~f=() => f(~step, ~reply),
  );
};
let in_flight = (): WorkerServer.Request.t =>
  switch (WorkerClient.latest_request^) {
  | Some({ request, _ }) => request
  | None => fail("no evaluation in flight")
  };
let in_flight_keys = () => List.map(in_flight().batch, ~f=fst);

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
    0,
    0,
  );

/* Whether two pages show the same editor, chats and settings, physically. A
   restored page is rebuilt around the present chats, so is not itself the old
   one. */
let same_parts = (a: History.Model.t, b: History.Model.t): bool => {
  let (x, y) = (scratchpad_of(a), scratchpad_of(b));
  phys_equal(x.editor, y.editor)
  && phys_equal(x.agent, y.agent)
  && phys_equal(a.current.globals.settings, b.current.globals.settings);
};

/* An export with these settings, one blank scratchpad, and no saved work for
   exercises or tutorials. */
let import_json = (settings: Settings.t): string => {
  let data: Export.all = {
    settings: Settings.Store.serialize(settings),
    explainThisModel: ExplainThisModel.Store.serialize(ExplainThisModel.init),
    scratch:
      ScratchMode.Persist.export_all(
        "scratch",
        ~default_current=0,
        ~default_names=["Scratch"],
      ),
    documentation: "",
    /* Not a color scheme, so that no theme is applied: Node has none */
    configuration: "",
    exercise:
      ExercisesMode.Store.sexp_of_exercise_export({
        cur_exercise: ExercisesMode.StoreExerciseKey.default(),
        exercise_data: [],
      })
      |> Sexplib.Sexp.to_string,
    tutorial:
      TutorialsMode.Store.sexp_of_exercise_export({
        cur_exercise: TutorialsMode.StoreTutorialKey.default(),
        exercise_data: [],
      })
      |> Sexplib.Sexp.to_string,
    log: "()",
  };
  data |> Export.yojson_of_all |> Yojson.Safe.to_string;
};

/* What undo leaves alone, and the rest. An action on the first kind of setting
   takes no undo step and keeps redo, and the setting stays as it is through
   undo and redo of an edit. One on the second kind is an undo step. */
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
    ShowLogPanel,
    ShowDebugPanel,
    Benchmark,
    ExplainThis(ToggleShowFeedback),
    ExplainThis(SetHighlight(Toggle)),
    CapUndoStack,
    AutoprobeMode,
    SetAutoprobe(All),
    SampleStickyInPlace,
    Evaluation(ShowSettings),
  ];
  /* These take no undo step either, but undo takes them back: the first with
     the Shortcuts config slide it comes from, and the second with the proof
     step it is sent along with. */
  let taken_back: list(Settings.Update.t) = [
    SetShortcutOverrides([("Undo", None)]),
    Evaluation(ForceShowRecord),
  ];
  let undo_steps: list(Settings.Update.t) = [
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
    ContextInspector,
    InstructorMode,
    DisplayWarnings,
    FlipAnimations,
    CompletionDisplay(Hidden),
    ToggleLineNumbers,
    ToggleRelativeLineNumbers,
    ShowRowLines,
    ShowIncrementalDeco,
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
    "a setting is either an undo step or left alone by undo and redo",
    `Quick,
    () => {
      let blank = mk_model();
      let edited = apply(blank, insert("1"));
      let no_step = (~kept, action) => {
        let state = check_state(action);
        let now = apply(edited, set(action));
        let undone = apply(now, undo);
        let settings = kept ? now : edited;
        state("undo", ~settings, ~text=blank, ~undo=0, ~redo=1, undone);
        let again = apply(undone, set(action));
        let settings = kept ? again : now;
        apply(again, redo)
        |> state("redo", ~settings, ~text=edited, ~undo=1, ~redo=0);
      };
      List.iter(left_alone, ~f=no_step(~kept=true));
      List.iter(taken_back, ~f=no_step(~kept=false));
      List.iter(
        undo_steps,
        ~f=action => {
          let state = check_state(action, ~text=edited);
          let now = apply(edited, set(action));
          let undone = apply(now, undo);
          state("undo", ~settings=edited, ~undo=1, ~redo=1, undone);
          apply(undone, redo)
          |> state("redo", ~settings=now, ~undo=2, ~redo=0);
        },
      );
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

/* Pins */

let focus_action = (a: Haz3lcore.Action.sample_focus): Page.Update.t =>
  Globals(ActiveEditor(Project(SampleFocus(a))));
/* The call is never checked against samples during update. */
let call: list(Haz3lcore.Id.t) = [Haz3lcore.Id.mk()];
let pin: Page.Update.t = focus_action(TogglePin(call));
let focus_of = (model: History.Model.t): Language.Sample.Focus.t =>
  Page.Update.get_editor(model.current).editor.state.zipper.refractors.
    sample_focus;
let pinned = (model: History.Model.t) =>
  Option.is_some(focus_of(model).pinned);

/* Probe UI actions */

/* "1" with a manual probe on it; placing one needs statics. */
let with_probe = (): History.Model.t => {
  CodeWithStatics.StaticsDebounce.force_on_next := true;
  /* without the ⇓ tail probe: on "1" it would hold an ephemeral probe,
     which ToggleManual suppresses instead of placing a manual one */
  let m = mk_model(~tail_probe=false, ());
  let m =
    apply(m, insert("1"))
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
/* The first manual probe. */
let probe_projector = (model: History.Model.t): Haz3lcore.Piece.projector => {
  let z = Page.Update.get_editor(model.current).editor.state.zipper;
  let (id, entry: Haz3lcore.Refractors.entry) =
    List.hd_exn(z.refractors.manuals);
  Haz3lcore.ProjectorCore.mk(
    ~id,
    Probe,
    Haz3lcore.Piece.Secondary({
      id: Haz3lcore.Id.mk(),
      content: Whitespace(" "),
    }),
    entry.model,
  );
};
/* What a probe-local action on it makes the view send, perhaps in a drag. */
let probe_action =
    (~drag=?, model: History.Model.t, a: Haz3lcore.ProbeProj.action)
    : Haz3lcore.Action.t => {
  let p = probe_projector(model);
  let info =
    Haz3lcore.ProjectorInfo.mk_info(
      ~show_implicit_quantifiers=false,
      p,
      ~sample_focus=focus_of(model),
      ~statics=Haz3lcore.PageStatics.empty,
      ~dynamics=Language.Dynamics.Map.empty,
    );
  let action =
    Haz3lcore.ProbeProj.sexp_of_action(a) |> Sexplib.Sexp.to_string;
  let local = () => ProjectorView.local_action(0, p, info, action);
  switch (drag) {
  | Some(id) => Haz3lcore.DragStep.within(id, local)
  | None => local()
  };
};
let probe_local = (~drag=?, model, a): Page.Update.t =>
  Globals(ActiveEditor(probe_action(~drag?, model, a)));
/* Whether model_step keeps SetModel(0, kind, new_model) an undo step. */
let model_step_historic =
    (
      before: CodeEditable.Model.t,
      kind: Haz3lcore.ProjectorCore.Kind.t,
      new_model: string,
    )
    : bool =>
  CodeEditable.Update.model_step(
    Project(SetModel(0, kind, new_model, None)),
    before,
    Updated.return(before),
  ).
    historic;

let probe = (m: History.Model.t): Haz3lcore.ProbeProj.probe_model =>
  Haz3lcore.ProbeProj.probe_model_of_sexp(
    Sexplib.Sexp.of_string(probe_model(m)),
  );

/* The drawer's sizes, and what sets one of them. */
type size =
  | Rows
  | Width(Haz3lcore.ProbeProj.DrawerWidth.owner);
let resize = (size, n: int): Haz3lcore.ProbeProj.action =>
  switch (size) {
  | Rows => SetDrawerRows(n)
  | Width(owner) => Haz3lcore.ProbeProj.DrawerWidth.resize(owner, n)
  };
/* As a drag does, on this render of the probe. */
let drag_to = (m: History.Model.t, size, n: int): Haz3lcore.ProbeProj.action =>
  switch (size) {
  | Rows => SetDrawerRows(n)
  | Width(owner) => Haz3lcore.ProbeProj.DrawerWidth.drag(probe(m), owner, n)
  };

/* The size that it has, set or not. */
let size_of = (m: History.Model.t, size): int =>
  switch (size) {
  | Rows => Haz3lcore.ProbeProj.DrawerHeight.cap(probe(m))
  | Width(owner) => Haz3lcore.ProbeProj.DrawerWidth.width(probe(m), owner)
  };

/* A drag through these sizes. A move marked as early comes before the render
   that the last one asked for. */
let drag_through =
    (m: History.Model.t, size, moves: list((bool, int))): History.Model.t => {
  let id = Haz3lcore.Id.mk();
  let (_, last) =
    List.fold(
      moves,
      ~init=(m, m),
      ~f=((rendered, now), (early, n)) => {
        let rendered = early ? rendered : now;
        let action =
          probe_local(~drag=id, rendered, drag_to(rendered, size, n));
        (rendered, apply(now, action));
      },
    );
  last;
};
let drag = (m, size, sizes) =>
  drag_through(m, size, List.map(sizes, ~f=n => (false, n)));

/* What Shift+Esc on a probe does. */
let shift_escape = (m: History.Model.t): History.Model.t => {
  let model =
    Haz3lcore.ProbeProj.(sexp_of_probe_model(reset(probe(m))))
    |> Sexplib.Sexp.to_string;
  apply(m, Globals(ActiveEditor(Project(ResetModel(0, Probe, model)))));
};

/* What a key or a click does to a probe. */
type change =
  | Resize(size, int)
  | Do(Haz3lcore.ProbeProj.action)
  | Pin
  | ShiftEscape;

/* Of a drag: a move to a size, or a key meanwhile. A move marked as early
   comes before the render that the last one asked for. */
type held =
  | Move(bool, int)
  | Meanwhile(change)
  | UndoMeanwhile
  | RedoMeanwhile;

type step =
  | Drag(size, list(held))
  | Change(change)
  | Undo
  | Redo;

let show_step = {
  let show_size =
    fun
    | Rows => "rows"
    | Width(Probe) => "width"
    | Width(Sample(id)) => sprintf("width of %d", id);
  let show_change =
    fun
    | Resize(size, n) => sprintf("%s to %d", show_size(size), n)
    | Do(a) => Haz3lcore.ProbeProj.show_action(a)
    | Pin => "pin or unpin"
    | ShiftEscape => "Shift+Esc";
  let show_held =
    fun
    | Move(early, n) => sprintf("%d%s", n, early ? "!" : "")
    | Meanwhile(c) => "(" ++ show_change(c) ++ ")"
    | UndoMeanwhile => "(undo)"
    | RedoMeanwhile => "(redo)";
  fun
  | Drag(size, moves) =>
    sprintf(
      "drag %s: %s",
      show_size(size),
      String.concat(~sep=" ", List.map(moves, ~f=show_held)),
    )
  | Change(c) => show_change(c)
  | Undo => "undo"
  | Redo => "redo";
};

/* A list, or an item of one. */
let fold_key = (item: option(int)): Haz3lcore.ValueOutline.path =>
  switch (item) {
  | None => {
      up: [],
      part: Some(List),
    }
  | Some(nth) => {
      up: [
        {
          through: List,
          name: None,
          nth,
        },
      ],
      part: None,
    }
  };

let gen_step: QCheck.Gen.t(step) = {
  open QCheck.Gen;
  /* on both sides of the default, and of the sizes that others have */
  let near =
    fun
    | Rows => 12 -- 17
    | Width(_) => 78 -- 82;
  let size =
    oneof_list([Rows, Width(Probe), Width(Sample(1)), Width(Sample(2))]);
  let key =
    oneof_list([fold_key(None), fold_key(Some(0)), fold_key(Some(1))]);
  let change =
    oneof_weighted([
      (3, size >>= (size => map(n => Resize(size, n), near(size)))),
      (3, map2((k, b) => Do(SetFold(k, b)), key, bool)),
      (1, map2((k, n) => Do(ShowItems(k, n)), key, 1 -- 3)),
      (1, return(Do(ToggleAutoRich))),
      (2, return(Pin)),
      (2, return(ShiftEscape)),
    ]);
  let held = size =>
    oneof_weighted([
      (4, map2((early, n) => Move(early, n), bool, near(size))),
      (1, map(c => Meanwhile(c), change)),
      (1, return(UndoMeanwhile)),
      (1, return(RedoMeanwhile)),
    ]);
  oneof_weighted([
    (
      3,
      size
      >>= (
        size => map(ms => Drag(size, ms), list_size(1 -- 6, held(size)))
      ),
    ),
    (5, map(c => Change(c), change)),
    (3, return(Undo)),
    (2, return(Redo)),
  ]);
};

/* What undo restores of a probe; and what of it is seen, where a size that is
   not set is the usual one. */
type shown_state = {
  model: string,
  pin: bool,
  seen: Haz3lcore.ProbeProj.probe_model,
};
let state = (m: History.Model.t): shown_state => {
  model: probe_model(m),
  pin: pinned(m),
  seen: {
    ...probe(m),
    drawer_rows: Some(size_of(m, Rows)),
    drawer_width: Some(size_of(m, Width(Probe))),
  },
};

/* The states before and after the one shown, the nearest first; and whether
   the last step is that of the drag going on. */
type timeline = {
  past: list(shown_state),
  now: shown_state,
  future: list(shown_state),
  of_drag: bool,
};

/* Undo and redo go through the states that each thing done left. A key or a
   click is one, if it changes something. The moves of a drag are one, unless
   the last is back where it began; a key meanwhile ends that one. */
let after = (~move, t: timeline, now: shown_state): timeline =>
  if (Poly.equal(now, t.now)) {
    t;
  } else {
    switch (t.past) {
    | [before, ...past] when move && t.of_drag =>
      Poly.equal(before, now)
        ? {
          past,
          now,
          future: [],
          of_drag: false,
        }
        : {
          ...t,
          now,
          future: [],
        }
    | past => {
        past: [t.now, ...past],
        now,
        future: [],
        of_drag: move,
      }
    };
  };

/* A size set changes that size alone. */
let sets_only = (size, m, m'): bool => {
  let (a, b) = (probe(m), probe(m'));
  let others = (p: Haz3lcore.ProbeProj.probe_model, id) =>
    List.filter(p.sample_widths, ~f=((other, _)) => other != id)
    |> List.sort(~compare=Poly.compare);
  let kept =
    switch (size) {
    | Rows => {
        ...b,
        drawer_rows: a.drawer_rows,
      }
    | Width(Probe) => {
        ...b,
        drawer_width: a.drawer_width,
      }
    | Width(Sample(id)) =>
      Poly.equal(others(a, id), others(b, id))
        ? {
          ...b,
          sample_widths: a.sample_widths,
        }
        : b
    };
  Poly.equal(kept, a);
};

let undo_is_a_list_of_states =
  QuickAndSlow.law(
    ~quick=24,
    ~count=300,
    "undo and redo go through what each action left",
    QCheck.make(
      ~print=
        steps => String.concat(~sep="\n", List.map(steps, ~f=show_step)),
      ~shrink=QCheck.Shrink.list,
      QCheck.Gen.(list_size(1 -- 12, gen_step)),
    ),
    steps => {
      let m0 = with_probe();
      let base = undo_len(m0);
      let agree = ((m, t)) => {
        let ok =
          Poly.equal(state(m), t.now)
          && undo_len(m) == base
          + List.length(t.past)
          && redo_len(m) == List.length(t.future);
        let seen =
          switch (t.past) {
          | [before, ..._] =>
            !Poly.equal((before.seen, before.pin), (t.now.seen, t.now.pin))
          | [] => true
          };
        !seen
          ? QCheck.Test.fail_report("an undo step that shows nothing")
          : ok
              ? (m, t)
              : QCheck.Test.fail_reportf(
                  "%d undo steps for %d, %d redo steps for %d",
                  undo_len(m) - base,
                  List.length(t.past),
                  redo_len(m),
                  List.length(t.future),
                );
      };
      let resized = (size, n, m, m') =>
        !sets_only(size, m, m')
          ? QCheck.Test.fail_report("it set another size as well")
          : size_of(m', size) == n
              ? m' : QCheck.Test.fail_report("it is not the size asked for");
      let change = ((m, t), c) => {
        let m' =
          switch (c) {
          | Resize(size, n) =>
            resized(size, n, m, apply(m, probe_local(m, resize(size, n))))
          | Do(a) => apply(m, probe_local(m, a))
          | Pin => apply(m, pin)
          | ShiftEscape => shift_escape(m)
          };
        let t' = after(~move=false, t, state(m'));
        agree((m', t'));
      };
      let rec take = ((m, t) as at, step) =>
        switch (step, t) {
        | (Undo, { past: [now, ...past], _ }) =>
          agree((
            apply(m, undo),
            {
              past,
              now,
              future: [t.now, ...t.future],
              of_drag: false,
            },
          ))
        | (Redo, { future: [now, ...future], _ }) =>
          agree((
            apply(m, redo),
            {
              past: [t.now, ...t.past],
              now,
              future,
              of_drag: false,
            },
          ))
        | (Undo | Redo, _) => at
        | (Change(c), _) => change(at, c)
        | (Drag(size, moves), _) =>
          let drag = Haz3lcore.Id.mk();
          let (at, _) =
            List.fold(
              moves, ~init=(at, m), ~f=(((m, t) as at, rendered), held) =>
              switch (held) {
              | Meanwhile(c) =>
                let (m, _) as at = change(at, c);
                (at, m);
              | UndoMeanwhile =>
                let (m, _) as at = take(at, Undo);
                (at, m);
              | RedoMeanwhile =>
                let (m, _) as at = take(at, Redo);
                (at, m);
              | Move(early, n) =>
                let rendered = early ? rendered : m;
                let m' =
                  apply(
                    m,
                    probe_local(~drag, rendered, drag_to(rendered, size, n)),
                  );
                /* one from an older render has what that had */
                let m' = early ? m' : resized(size, n, m, m');
                (agree((m', after(~move=true, t, state(m')))), rendered);
              }
            );
          let (m, t) = at;
          (
            m,
            {
              ...t,
              of_drag: false,
            },
          );
        };
      let start = (
        m0,
        {
          past: [],
          now: state(m0),
          future: [],
          of_drag: false,
        },
      );
      /* and all the way back */
      let rec back = ((_, t) as at) =>
        List.is_empty(t.past) || back(take(at, Undo));
      back(List.fold(steps, ~init=start, ~f=take));
    },
  );

let source_of = (m: History.Model.t) =>
  Page.Update.get_editor(m.current).editor.state.zipper
  |> Haz3lcore.MakeTerm.semantic_source;

/* Check the source after each real history step. The shards of a tile
   may be apart. They agree on its form and never claim the same shard.
   A projector and its wrapped syntax intentionally share an id. */
let unique = (m: History.Model.t) => {
  open Haz3lcore;
  let seen = Hashtbl.create((module Id.Key));
  let split = ref(false);
  let rec visit = (p: Piece.t) =>
    switch (p) {
    | Projector(pr) => visit(pr.syntax)
    | Tile(t) =>
      let earlier =
        switch (Hashtbl.find(seen, t.id)) {
        | None => []
        | Some(Some((form, shards))) when Poly.equal(form, t.form) =>
          split := true;
          shards;
        | Some(_) => QCheck.Test.fail_report("id shared with another piece")
        };
      let shards = earlier @ t.shards;
      if (List.contains_dup(shards, ~compare=Int.compare)) {
        QCheck.Test.fail_report("two copies of the same shard");
      };
      Hashtbl.set(seen, ~key=t.id, ~data=Some((t.form, shards)));
      List.iter(t.children, ~f=List.iter(~f=visit));
    | Secondary(_)
    | Grout(_) =>
      if (Hashtbl.mem(seen, Piece.id(p))) {
        QCheck.Test.fail_reportf("repeated id in %s", text_of(m));
      };
      Hashtbl.set(seen, ~key=Piece.id(p), ~data=None);
    };
  let source = source_of(m);
  List.iter(source, ~f=visit);
  if (split^
      && List.contains_dup(
           Segment.ids(Segment.reassemble(source)),
           ~compare=Id.compare,
         )) {
    QCheck.Test.fail_reportf(
      "shards still apart after reassembly in %s",
      text_of(m),
    );
  };
  m;
};

/* The independent copy follows every real History transition, including
   a fork after undo. Rejected moves are still checked as unchanged states. */
let reached = (m, next) => {
  ignore(Test_EditReplay.replay(source_of(m), source_of(next)));
  unique(next);
};
let history_step = (m, key) => reached(m, apply(m, key));

let delete = (direction: Util.Direction.t): Page.Update.t =>
  Globals(ActiveEditor(Destruct(Local(direction, ByChar))));

/* Both delete keys must remove y and undo must restore y with its id.
   No error in this prefix is an impossible random move. */
let fork = right => {
  let start =
    List.fold(
      [insert("x"), insert(" "), insert("y")],
      ~init=mk_model(),
      ~f=history_step,
    );
  let at =
    right
      ? history_step(
          start,
          Globals(ActiveEditor(Move(Local(Left, ByChar)))),
        )
      : start;
  let gone = history_step(at, delete(right ? Right : Left));
  if (String.is_substring(text_of(gone), ~substring="y")) {
    QCheck.Test.fail_report("deletion did not remove y");
  };
  let restore = m => {
    let back = history_step(m, undo);
    if (!Poly.equal(source_of(at), source_of(back))) {
      QCheck.Test.fail_report("undo did not restore the operand and its id");
    };
    back;
  };
  let again = history_step(restore(gone), redo);
  if (!Poly.equal(source_of(gone), source_of(again))) {
    QCheck.Test.fail_report("redo did not repeat the deletion");
  };
  history_step(restore(again), insert("+"));
};

let history_keys = n =>
  switch (n mod 10) {
  | 0 => [undo]
  | 1 => [redo]
  | 2 => [delete(n / 10 mod 2 == 0 ? Left : Right)]
  | 3 => [delete(n / 10 mod 2 == 0 ? Left : Right), undo]
  | 4 => [insert(" "), insert("y"), delete(Left), undo, insert("+")]
  | _ => [Globals(ActiveEditor(Test_RoundtripFuzz.action_of(n / 10)))]
  };

/* A random key can be refused at this cursor. No other exception is a key refusal. */
let random_history_step = (m, key) => {
  let next =
    try(apply(m, key)) {
    | Updated.InvalidAction
    | Haz3lcore.Action.Failure.Exception(
        Cant_move | Cant_destruct | Cant_insert,
      ) => m
    };
  reached(m, next);
};

/* Every reached state has unique ids and replays with those ids on a separate copy. */
let unique_after_history =
  QuickAndSlow.law(
    ~quick=3,
    ~count=400,
    "undo, redo and a new branch keep a single owner for each replayed id",
    QCheck.(
      pair(
        int_bound(2),
        list_size(Gen.int_range(1, 20), int_bound(100000)),
      )
    ),
    ((start, ns)) => {
      let first =
        start == 0
          ? history_step(mk_model(), insert("x")) : fork(start == 2);
      ignore(
        List.fold(
          List.concat_map(ns, ~f=history_keys),
          ~init=first,
          ~f=random_history_step,
        ),
      );
      true;
    },
  );

/* A replay with a live cache cannot test what History actually saves. */
module Definitions = {
  let editor = (m: History.Model.t) => Page.Update.get_editor(m.current);
  let verified = (from, m: History.Model.t) => {
    let e = editor(m);
    Test_TypesByDefinition.check_editor(
      ~settings=m.current.globals.settings.core,
      ~root=e.editor.root,
      ~previous=editor(from).statics,
      e.editor.state.zipper,
      e.statics,
    );
    m;
  };
  let input_text = m => CorpusUtil.text_of(source_of(m));
  let edit = (~step, m, key) => {
    let next = step(m, key);
    IncrementalCheck.require(
      "a new check after an edit",
      Option.is_some(editor(next).statics.definitions),
    );
    /* Deleting e from true may immediately offer it as a completion.
       Compare what the checker reads, even when the display is unchanged. */
    IncrementalCheck.require(
      "the edit changed the source",
      !String.equal(input_text(m), input_text(next)),
    );
    verified(m, next);
  };

  /* The snapshot, before any new calculation, must retain precisely
     the old answers and no walk. */
  let snapshot = (~expected, m, key) => {
    let next = apply(m, key);
    let st = editor(next).statics;
    IncrementalCheck.require(
      "a restored page has no walk",
      Option.is_none(st.definitions),
    );
    IncrementalCheck.require(
      "the answers are restored by identity",
      phys_equal(st.info_map, editor(expected).statics.info_map),
    );
    next;
  };

  /* A forced calculation after navigation can already build a new
     walk. Both before and after calculation, judge the restored ids,
     probes, types and warnings against the restored program. */
  let branch = (~step, ~navigate, first, second) => {
    let restore = (expected, m, key) => {
      let next = navigate(~expected, m, key);
      IncrementalCheck.require(
        "the original text and its ids were restored",
        IncrementalCheck.same(source_of(next), source_of(expected)),
      );
      verified(m, next);
    };
    let back = restore(first, second, undo);
    let again = restore(second, back, redo);
    let back = restore(first, again, undo);
    let fork = edit(~step, back, insert("3"));
    IncrementalCheck.require(
      "editing drops the old redo",
      redo_len(fork) == 0,
    );
    IncrementalCheck.require(
      "the fork differs from the discarded future",
      !String.equal(input_text(second), input_text(fork)),
    );
    fork;
  };

  let digits = () =>
    with_stub_worker((~step, ~reply as _) => {
      let first = edit(~step, mk_model(), insert("1"));
      let fork =
        branch(
          ~step,
          ~navigate=snapshot,
          first,
          edit(~step, first, insert("2")),
        );
      check(string, "fork from 1", "13", text_of(fork));
    });

  let deletes = QuickAndSlow.aim("Delete");
  let backspaces = QuickAndSlow.aim("Backspace");
  /* Delete or Backspace at the last operand, undo, redo and fork. */
  let history = (~after, (right, text)) => {
    with_stub_worker((~step, ~reply as _) => {
      let first =
        edit(~step, mk_model(), Globals(ActiveEditor(Paste(text))));
      let left: Page.Update.t =
        Globals(ActiveEditor(Move(Local(Left, ByChar))));
      let at = right ? verified(first, step(first, left)) : first;
      let second = edit(~step, at, delete(right ? Right : Left));
      after(second);
      ignore(
        branch(
          ~step,
          ~navigate=(~expected as _, m, key) => step(m, key),
          at,
          second,
        ),
      );
    });
    QuickAndSlow.reach(right ? deletes : backspaces);
    true;
  };
};

/* Give every program a final operand whose last character can be
   removed from either side, independently of the code under test. */
let history_program = {
  module L = Test_LabeledLiteral;
  module M = Test_UnusedWarnings.Mentions;
  open QCheck.Gen;
  let body =
    oneof([
      map(EditorWork.let_chain, int_range(2, 8)),
      map(L.print, L.literal),
      map((m: M.program) => m.text, M.program),
    ]);
  map2(
    (text, last) => "let v = (" ++ text ++ ") in " ++ last,
    body,
    oneof_list(["10", "1", "true", "v"]),
  );
};

let type_history = (
  "TypesByDefinition.History",
  QuickAndSlow.law(
    ~quick=1,
    ~count=60,
    ~aims=[Definitions.deletes, Definitions.backspaces],
    ~slow_cases=QCheck.(pair(bool, make(~print=s => s, history_program))),
    "fresh checking agrees through deletion, undo, redo and a new branch",
    QCheck.(pair(bool, always(EditorWork.let_chain(2)))),
    Definitions.history(~after=ignore),
  )
  @ [
    test_case("deleting the end of true", `Quick, () =>
      ignore(
        Definitions.history(
          ~after=
            m =>
              check(
                string,
                "checked source",
                "tru",
                Definitions.input_text(m),
              ),
          (false, "true"),
        ),
      )
    ),
  ],
);

let tests = (
  "Undo",
  [
    test_case(
      "undo and redo keep the answers but release the definition walk",
      `Quick,
      Definitions.digits,
    ),
    test_case(
      "undo keeps a deleted tile's id out of the next hole",
      `Quick,
      () => {
        open Haz3lcore;
        let ids = (m: History.Model.t) =>
          Page.Update.get_editor(m.current).editor.state.zipper
          |> MakeTerm.semantic_source
          |> Segment.ids;
        let run = keys => List.fold_left(keys, ~init=mk_model(), ~f=apply);
        let backspace: Page.Update.t =
          Globals(ActiveEditor(Destruct(Local(Left, ByChar))));
        /* A deletion can transfer an id to its own replacement. */
        let m = run([insert("1"), insert("+"), insert("2")]);
        let deleted = apply(m, backspace);
        check(string, "deleted 2", "1+?", text_of(deleted));
        check(
          bool,
          "the hole replacing 2 keeps its id",
          true,
          Poly.equal(ids(m), ids(deleted)),
        );
        /* Deleting y leaves no hole. Restore y and make a new hole. */
        let m =
          run([
            insert("x"),
            insert(" "),
            insert("y"),
            backspace,
            undo,
            insert("+"),
          ]);
        check(
          bool,
          "restored y, then inserted +",
          true,
          String.is_suffix(text_of(m), ~suffix="y+?"),
        );
        check(
          bool,
          "all distinct",
          false,
          List.contains_dup(ids(m), ~compare=Id.compare),
        );
      },
    ),
    test_case(
      "rename from a row survives a refusal and takes one undo step",
      `Quick,
      () =>
      with_stub_worker((~step, ~reply as _) => {
        let start =
          step(
            step(mk_model(), Start),
            Globals(ActiveEditor(Paste("let x = 1 in x"))),
          );
        let editor = Page.Update.get_editor(start.current);
        let target =
          Haz3lcore.Rename.target(
            Haz3lcore.PageStatics.of_cache(editor.statics),
            editor.editor.state.zipper,
          )
          |> Result.ok_or_failwith;
        let field = (action): Page.Update.t =>
          Editors(Scratch(CellAction(MainEditor(RenameField(action)))));
        let opened = step(start, field(Open(Some(target.site))));
        let draft = model =>
          Option.value_exn(
            Page.Update.get_editor(model.History.Model.current).rename,
          );
        let submit = (model, name) =>
          step(model, field(Submit(draft(model), name)));
        let concurrent = step(opened, Globals(ActiveEditor(Paste(" "))));
        let restored = step(concurrent, undo);
        check(
          string,
          "intervening edit undone",
          text_of(start),
          text_of(restored),
        );
        check(
          bool,
          "undo does not reopen a field",
          true,
          Option.is_none(Page.Update.get_editor(restored.current).rename),
        );
        let refused = submit(opened, "let");
        check(
          bool,
          "reason shown",
          true,
          Option.is_some(draft(refused).error),
        );
        check(int, "no extra step", undo_len(start), undo_len(refused));
        let changed = submit(refused, "total");
        check(
          string,
          "name and use",
          "let total = 1 in total",
          text_of(changed),
        );
        check(int, "one edit", undo_len(start) + 1, undo_len(changed));
        let back = step(changed, undo);
        check(string, "text restored", text_of(start), text_of(back));
        check(
          bool,
          "no draft restored",
          true,
          Option.is_none(Page.Update.get_editor(back.current).rename),
        );
        check(string, "redo", text_of(changed), text_of(step(back, redo)));
      })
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
        check(
          bool,
          "undo restores the exact pre-edit model",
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
        switch (apply(m0, undo)) {
        | _ => fail("undo on an empty stack should raise InvalidAction")
        | exception Updated.InvalidAction => ()
        };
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
          "redo restores the exact post-edit model",
          true,
          same_parts(m3, m1),
        );
        check(int, "redo moved the entry back to undo", 1, undo_len(m3));
        check(int, "redo stack is empty again", 0, redo_len(m3));
        switch (apply(m3, redo)) {
        | _ => fail("redo with nothing to redo should raise InvalidAction")
        | exception Updated.InvalidAction => ()
        };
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
        let id = scratchpad_of(m).agent.chat_system.current;
        let name = (m, title) =>
          apply(
            m,
            Editors(
              Scratch(AgentAction(HandleChatNamingResponse(title, id))),
            ),
          );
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
      "undo and redo reapply Probes defaults when the lesson changes",
      `Slow,
      () => {
        module Probes = Test_TutorialProbeSettings;
        Probes.with_settings((_, _) => {
          let m = mk_model();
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
                ],
              }),
            );
          let auto = m => ref(settings_of(m).autoprobe_mode);
          let m = apply_with_scheduled(m, Start);
          let edited = apply_with_scheduled(m, set(Statics));
          /* Lesson navigation is non-historic. Undoing the edit will also
             take us back to the first lesson. */
          let bonus =
            apply_with_scheduled(
              edited,
              Editors(Tutorial(SwitchExercise(1))),
            );
          Probes.check_settings("bonus", auto(bonus), All, Many, Hybrid);
          let restored = apply_with_scheduled(bonus, undo);
          Probes.check_settings("undo", auto(restored), Off, Single, Simple);
          check(int, "defaults preserve redo", 1, redo_len(restored));
          let redone = apply_with_scheduled(restored, redo);
          Probes.check_settings("redo", auto(redone), All, Many, Hybrid);
          check(int, "defaults add no history", 1, undo_len(redone));
        });
      },
    ),
    test_case(
      "a Shortcuts worker result arriving after undo cannot overwrite the restored bindings",
      `Slow,
      () =>
      with_stub_worker((~step, ~reply) => {
        let v0 = shortcuts_value(Bound([Meta], "z"));
        let v1 = shortcuts_value(Unbound);
        let check_bindings = (label, value, m: History.Model.t) =>
          check(
            list(pair(string, option(string))),
            label,
            ShortcutConfiguration.overrides_of_value(value),
            m.current.globals.settings.shortcut_overrides,
          );
        let first = step(mk_model(), Editors(ShowConfig(Shortcuts)));
        let first = reply(first, in_flight().request_id, v0);
        check_bindings("first evaluation", v0, first);
        let reset = step(first, Editors(Configuration(ResetCurrent)));
        let stale = in_flight().request_id;
        let after = reply(step(reset, undo), stale, v1);
        check_bindings("late reply ignored", v0, after);
        /* and one that the page had received, but not yet applied */
        let answer: EvalResult.Update.t =
          Answer(
            stale,
            UpdateResult(
              ResultOk({
                result: v1,
                state: Language.EvaluatorState.empty,
              }),
            ),
          );
        step(
          after,
          Editors(Configuration(CellAction(ResultAction(answer)))),
        )
        |> check_bindings("waiting answer ignored", v0);
        check(int, "redo remains available", 1, redo_len(after));
        let redone = step(after, redo);
        let fresh = in_flight().request_id;
        check(bool, "redo restarted the evaluation", true, fresh != stale);
        check_bindings("fresh reply accepted", v1, reply(redone, fresh, v1));
      })
    ),
    test_case(
      "switching config slides drops the evaluation of the slide being left",
      `Slow,
      () =>
      with_stub_worker((~step, ~reply) => {
        let position = (m: History.Model.t) =>
          switch (m.current.editors) {
          | Config(c) => (c.current, List.length(c.configs))
          | Scratch(_)
          | Documentation(_)
          | Tutorial(_)
          | Exercises(_) => fail("expected configuration mode")
          };
        let overrides = m => settings_of(m).shortcut_overrides;
        let m = step(mk_model(), Editors(ShowConfig(Shortcuts)));
        let m =
          reply(
            m,
            in_flight().request_id,
            shortcuts_value(Bound([Meta], "z")),
          );
        let (shortcuts, n) = position(m);
        let switch_to = (i): Page.Update.t =>
          Editors(Configuration(SwitchConfig(i)));
        let other = (shortcuts + 1) mod n;
        let away = step(m, switch_to(other));
        let stale = in_flight().request_id;
        let back =
          reply(
            step(away, switch_to(shortcuts)),
            stale,
            Language.IdTagged.FreshGrammar.Exp.int(1),
          );
        check(
          list(pair(string, option(string))),
          "the other slide's reply does not change the shortcuts",
          overrides(m),
          overrides(back),
        );
        ignore(step(back, switch_to(other)));
        check(
          bool,
          "returning restarts its evaluation",
          true,
          in_flight().request_id != stale,
        );
      })
    ),
    test_case(
      "undo and redo on the Shortcuts config slide restore shortcut_overrides",
      `Slow,
      () =>
      with_stub_worker((~step, ~reply) => {
        let overrides_t = list(pair(string, option(string)));
        let answer = (v, m) => reply(m, in_flight().request_id, v);
        let v0 = shortcuts_value(Bound([Meta], "z"));
        let v1 = shortcuts_value(Unbound);
        let o0 = ShortcutConfiguration.overrides_of_value(v0);
        let o1 = ShortcutConfiguration.overrides_of_value(v1);
        check(
          bool,
          "v0 and v1 produce distinct overrides",
          true,
          !
            List.equal(
              ((a, x), (b, y)) =>
                String.equal(a, b) && Option.equal(String.equal, x, y),
              o0,
              o1,
            ),
        );
        let m0 =
          mk_model()
          |> step(_, Editors(ShowConfig(Shortcuts)))
          |> step(_, MakeActive(Configuration(Cell(MainEditor))))
          |> answer(v0);
        check(
          overrides_t,
          "initial evaluation sets shortcut_overrides",
          o0,
          m0.current.globals.settings.shortcut_overrides,
        );
        let undo0 = undo_len(m0);
        let m1 = m0 |> step(_, insert("1")) |> answer(v1);
        check(
          int,
          "edit + evaluation pushed only one undo entry",
          undo0 + 1,
          undo_len(m1),
        );
        check(
          overrides_t,
          "post-edit evaluation updated shortcut_overrides",
          o1,
          m1.current.globals.settings.shortcut_overrides,
        );
        let m2 = step(m1, undo);
        check(
          overrides_t,
          "undo restores pre-edit shortcut_overrides",
          o0,
          m2.current.globals.settings.shortcut_overrides,
        );
        let m3 = step(m2, redo);
        check(
          overrides_t,
          "redo restores post-edit shortcut_overrides",
          o1,
          m3.current.globals.settings.shortcut_overrides,
        );
      })
    ),
    test_case(
      "settings persistence drops a hovered id and retains Highlight All",
      `Quick,
      () => {
        let hovered = settings_of(apply(mk_model(), hover));
        let saved = Settings.Store.serialize(hovered);
        check(
          string,
          "no hover id serialized",
          Settings.Store.serialize(Settings.Model.init),
          saved,
        );
        let read = blob =>
          (blob |> Sexplib.Sexp.of_string |> Settings.t_of_sexp).explainThis.
            highlight;
        let all =
          apply(mk_model(), set(ExplainThis(SetHighlight(Toggle))));
        check_highlight(
          "All persists",
          All,
          read(Settings.Store.serialize(settings_of(all))),
        );
      },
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
      "undo and redo restart an evaluation dropped on the way to Configuration",
      `Slow,
      () => {
        let m = mk_model();
        let settings = settings_of(m);
        let exercise = spec =>
          Editors.Model.Exercises({
            current: 0,
            exercises: [
              ExercisesMode.Model.exercise_of_spec(
                ~settings,
                ~instructor_mode=false,
                spec,
              ),
            ],
          });
        let documentation: Editors.Model.t =
          switch (m.current.editors) {
          | Scratch(s) => Documentation(s)
          | Documentation(_)
          | Tutorial(_)
          | Exercises(_)
          | Config(_) => fail("expected scratch mode")
          };
        List.iter(
          ~f=
            ((label, editors)) =>
              with_stub_worker((~step, ~reply as _) => {
                let m = step(with_editors(m, editors), Refresh);
                let keys = in_flight_keys();
                let config = step(m, Editors(ShowConfig(Shortcuts)));
                let back = step(config, undo);
                check(
                  list(string),
                  label ++ ": undo restarts every cell",
                  keys,
                  in_flight_keys(),
                );
                let again = step(step(back, redo), undo);
                check(
                  list(string),
                  label ++ ": and again after redo",
                  keys,
                  in_flight_keys(),
                );
                ignore(again);
              }),
          [
            ("Scratch", m.current.editors),
            ("Documentation", documentation),
            (
              "Tutorial",
              Tutorial({
                current: 0,
                exercises: [
                  TutorialsMode.Exercise.of_model(
                    TutorialMode.Model.of_spec(
                      ~settings=settings.core,
                      ~instructor_mode=false,
                      Test_TutorialProbeSettings.lesson(
                        "Probes / Arithmetic and Holes",
                      ),
                    ),
                  ),
                ],
              }),
            ),
            ("Code exercise", exercise(Ex_OddlyRecursive.exercise)),
            (
              "Derivation exercise",
              exercise(Ex_EvaluationDerivation.exercise),
            ),
            ("Theorem exercise", exercise(Ex_ReverseReverse.exercise)),
          ],
        );
      },
    ),
    test_case(
      "undo during an evaluation never shows the undone program's result",
      `Quick,
      () =>
      with_stub_worker((~step, ~reply) => {
        let value = n => Language.IdTagged.FreshGrammar.Exp.int(n);
        let result = m =>
          switch (EvalResult.Model.get_value(scratchpad_of(m).editor.result)) {
          | None => "pending"
          | Some(e) =>
            switch (Language.Exp.term_of(e)) {
            | Atom(Int(n)) => Util.Bigint.to_string(n)
            /* The replies below are all int literals, so any other term, of
               whatever form, is a failure. */
            | _ => fail("expected an int")
            }
          };
        let one = step(mk_model(), insert("1"));
        let one = reply(one, in_flight().request_id, value(1));
        check(string, "evaluated", "1", result(one));
        /* The undone edit's reply arrives after the undo. */
        let two = step(one, insert("2"));
        let stale = in_flight().request_id;
        let undone = reply(step(two, undo), stale, value(12));
        check(string, "late reply dropped", "1", result(undone));
        /* The restored program's own evaluation was superseded. */
        let three = step(step(undone, redo), insert("3"));
        let three = reply(three, in_flight().request_id, value(123));
        check(string, "evaluated", "123", result(three));
        let undone = step(three, undo);
        check(string, "restarted", "pending", result(undone));
        let undone = reply(undone, in_flight().request_id, value(12));
        check(string, "and completes", "12", result(undone));
      })
    ),
    test_case(
      "undo and redo keep explanation choices and the settings search",
      `Quick,
      () => {
        let check_kept = (label, m: History.Model.t) => {
          check(
            bool,
            label ++ " keeps the open explanation menu",
            true,
            m.current.explain_this.specificity_open,
          );
          check(
            string,
            label ++ " keeps the settings search",
            "abc",
            m.current.globals.live.settings_filter,
          );
        };
        let m =
          List.fold(
            ~init=apply(mk_model(), insert("1")),
            ~f=apply,
            [
              Page.Update.ExplainThis(SpecificityOpen(true)),
              Globals(SetSettingsFilter("abc")),
            ],
          );
        let undone = apply(m, undo);
        check_kept("undo", undone);
        check_kept("redo", apply(undone, redo));
      },
    ),
    test_case(
      "chats changed since the last autosave survive leaving the page",
      `Slow,
      () => {
        let saved = HazelDB.cache^;
        module Js = Js_of_ocaml.Js;
        let global = Js.Unsafe.global;
        let confirm: Js.Unsafe.any = Js.Unsafe.get(global, "confirm");
        Js.Unsafe.set(global, "confirm", Js.wrap_callback(_ => Js._true));
        Exn.protect(
          ~finally=
            () => {
              HazelDB.cache := saved;
              Js.Unsafe.set(global, "confirm", confirm);
            },
          ~f=
            () => {
              let chats = (a: ChatSystem.Update.Action.t) =>
                assistant(ChatSystemAction(a));
              let has = (m, id) =>
                Haz3lcore.Id.Map.mem(
                  scratchpad_of(m).agent.chat_system.chat_map,
                  id,
                );
              /* saves a chat, then deletes it and gets a reply in another,
                 as if both happened just before the page is left */
              let change = m => {
                let gone = chat_id(m);
                let m =
                  apply(apply(m, chats(NewChat("system", "notes"))), Save);
                let kept = chat_id(m);
                let m = apply(m, chats(DeleteChat(gone)));
                let m = apply(m, assistant(llm_reply("Hello", kept)));
                let verify = (label, m) => {
                  check(
                    bool,
                    label ++ ": reply kept",
                    true,
                    says(m, kept, "Hello"),
                  );
                  check(
                    bool,
                    label ++ ": deleted chat",
                    false,
                    has(m, gone),
                  );
                };
                (m, verify);
              };
              let switch_to = mode => Page.Update.Editors(SwitchMode(mode));

              /* undoing a switch of the mode */
              let (m, verify) = change(apply(mk_model(), insert("1")));
              let away = apply(m, switch_to(Documentation));
              verify("undo of a mode switch", apply(away, undo));
              /* switching back */
              verify("switching back", apply(away, switch_to(Scratch)));
              /* leaving by showing a config slide */
              let (m, verify) = change(apply(away, switch_to(Scratch)));
              let config = apply(m, Editors(ShowConfig(Shortcuts)));
              verify("after a config slide", apply(config, undo));
              /* undoing and redoing from another mode */
              let (m, verify) = change(apply(away, switch_to(Scratch)));
              let left = apply(apply(m, switch_to(Documentation)), undo);
              verify("redo and undo", apply(apply(left, redo), undo));
              /* undoing the addition of a slide */
              let added = apply(mk_model(), Editors(Scratch(AddSlide)));
              let (m, verify) = change(added);
              verify("redo of a new slide", apply(apply(m, undo), redo));

              /* deleting a slide and undoing that */
              let added = apply(mk_model(), Editors(Scratch(AddSlide)));
              let (m, verify) = change(added);
              let deleted = apply(m, Editors(Scratch(DeleteSlide)));
              verify("undo of a slide deletion", apply(deleted, undo));
            },
        );
      },
    ),
    test_case(
      "an edit by the assistant is undoable",
      `Quick,
      () => {
        let m = apply(mk_model(), insert("1"));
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
        let m = apply(apply(mk_model(), insert("1")), undo);
        let id = scratchpad_of(m).agent.chat_system.current;
        List.iter(
          ~f=
            ((label, a)) => {
              let after = apply(m, Editors(Scratch(AgentAction(a))));
              check(int, label ++ ": no undo entry", 0, undo_len(after));
              check(int, label ++ ": redo kept", 1, redo_len(after));
            },
          [
            ("help", Agent.Update.Action.RunSlashCommandHelp(id)),
            ("cost", RunSlashCommandCost(id)),
            ("key", RunSlashCommandShowKey(id)),
            ("credits", RunSlashCommandFetchCredits(id)),
            ("usage", RunSlashCommandFetchUsage(id)),
            ("reply", llm_reply("Hello", id)),
            ("title", HandleChatNamingResponse("Sum", id)),
            (
              "error",
              ApiErrorResponse(
                id,
                Message.Utils.mk_api_failure_message("down"),
                MainRequest(0),
              ),
            ),
            (
              "command output",
              AppendSlashCommandOutput(id, Notice("done")),
            ),
            ("send", SendMessage(Message.Utils.mk_user_message("hi"), id)),
            ("new chat", ChatSystemAction(NewChat("system", "notes"))),
            ("delete chat", ChatSystemAction(DeleteChat(id))),
          ],
        );
      },
    ),
    test_case(
      "an import that leaves a Probes lesson keeps the imported auto-probe",
      `Slow,
      () => {
        module Probes = Test_TutorialProbeSettings;
        let saved = HazelDB.cache^;
        Exn.protect(
          ~finally=() => HazelDB.cache := saved,
          ~f=
            () =>
              Probes.with_settings((_, _) => {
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
                let json =
                  import_json({
                    ...settings_of(m),
                    autoprobe_mode: Off,
                  });
                let imported =
                  apply_with_scheduled(
                    in_lesson,
                    Globals(FinishImportAll(Some(json))),
                  );
                let check_auto = (label, expected, m) =>
                  check(
                    bool,
                    label,
                    true,
                    Haz3lcore.AutoProbe.equal(
                      settings_of(m).autoprobe_mode,
                      expected,
                    ),
                  );
                check_auto("imported", Off, imported);
              }),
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
      "undo keeps the current font metrics",
      `Quick,
      () => {
        /* On load a slide's default is applied (historic) before the font
           is first measured, so the undo entry holds placeholder metrics */
        let m0 = mk_model();
        let m1 = apply(m0, insert("1"));
        let fm: FontMetrics.t = {
          row_height: 25.,
          col_width: 10.4,
        };
        let m2 = apply(m1, Globals(SetFontMetrics(fm)));
        let m3 = apply(m2, undo);
        check(
          bool,
          "undo kept the measured font",
          true,
          FontMetrics.equal(m3.current.globals.live.font_metrics, fm),
        );
        /* Re-measure (e.g. zoom) while undone: redo keeps the new metrics,
           not the ones the redo entry was taken with */
        let fm2: FontMetrics.t = {
          row_height: 30.,
          col_width: 12.,
        };
        let m4 = apply(m3, Globals(SetFontMetrics(fm2)));
        let m5 = apply(m4, redo);
        check(
          bool,
          "redo kept the re-measured font",
          true,
          FontMetrics.equal(m5.current.globals.live.font_metrics, fm2),
        );
      },
    ),
    test_case(
      "undo and redo keep the held modifier keys",
      `Quick,
      () => {
        /* Cmd+Z runs with Cmd held; the snapshot was taken with it up */
        let m0 = mk_model();
        let m1 = apply(m0, insert("1"));
        let m2 = apply(m1, Globals(SetMetaDown(true)));
        let m3 = apply(m2, undo);
        check(
          bool,
          "undo kept Cmd held",
          true,
          m3.current.globals.live.meta_down,
        );
        /* Redo from the command palette, with Cmd released; the redo entry
           was taken with it held */
        let m4 = apply(m3, Globals(SetMetaDown(false)));
        let m5 = apply(m4, redo);
        check(
          bool,
          "redo kept Cmd released",
          false,
          m5.current.globals.live.meta_down,
        );
      },
    ),
    test_case(
      "hiding the outline and resizing both panels leave undo for the edit",
      `Quick,
      () => {
        let initial = mk_model();
        let m = apply(initial, insert("1"));
        let m = apply(m, Globals(Set(ShowOutline(false))));
        let m = apply(m, Globals(Set(OutlineWidth(321))));
        let m = apply(m, Globals(Set(SidebarWidth(507))));
        let undone = apply(m, undo);
        check(
          string,
          "undid the insertion",
          text_of(initial),
          text_of(undone),
        );
        check(
          option(bool),
          "still hidden",
          Some(false),
          undone.current.globals.settings.outline_visible,
        );
        check(
          int,
          "kept width",
          321,
          undone.current.globals.settings.outline_width,
        );
        check(
          int,
          "kept sidebar width",
          507,
          undone.current.globals.settings.sidebar_width,
        );
      },
    ),
    test_case(
      "undoing a reset brings back the outline with its folds",
      `Quick,
      () => {
        let outline = (m: History.Model.t) =>
          switch (m.current.editors) {
          | Scratch({ scratchpads, current }) =>
            switch (List.nth_exn(scratchpads, current).kind) {
            | Code({ outline, _ }) => outline
            | Drv(_) => fail("expected a code slide")
            }
          | Documentation(_)
          | Exercises(_)
          | Tutorial(_)
          | Config(_) => fail("expected scratch mode")
          };
        let initial = apply(mk_model(), insert("1"));
        let reset = apply(initial, Editors(Scratch(ResetCurrent)));
        check(
          bool,
          "the same outline",
          true,
          phys_equal(outline(initial), outline(apply(reset, undo))),
        );
      },
    ),
    test_case(
      "undo keeps the visible rows within the same editor",
      `Quick,
      () => {
        let rows = (first, last): Globals.VisibleRows.t => {
          first,
          last,
        };
        let m0 =
          apply(
            mk_model(~autoprobe=All, ()),
            Globals(UpdateVisibleRows(Some(rows(0, 40)))),
          );
        let m1 = apply(m0, insert("1"));
        /* Scroll down: the snapshot still holds the old range */
        let m2 =
          apply(m1, Globals(UpdateVisibleRows(Some(rows(30, 70)))));
        let m3 = apply(m2, undo);
        check(
          bool,
          "undo kept the scrolled range",
          true,
          Option.equal(
            Globals.VisibleRows.equal,
            m3.current.globals.live.visible_rows,
            Some(rows(30, 70)),
          ),
        );
      },
    ),
    test_case(
      "undo into another editor resets the visible rows",
      `Quick,
      () => {
        /* The live range belongs to the current slide; a restored state
           showing a different slide has it re-measured */
        let rows = (first, last): Globals.VisibleRows.t => {
          first,
          last,
        };
        let key = (m: History.Model.t) =>
          Editors.Model.editor_key(m.current.editors);
        let m0 =
          apply(
            mk_model(~autoprobe=All, ()),
            Globals(UpdateVisibleRows(Some(rows(0, 40)))),
          );
        /* Adding a slide is undoable and switches to the new slide */
        let m1 = apply(m0, Editors(Scratch(AddSlide)));
        check(
          bool,
          "switched to another slide",
          true,
          !String.equal(key(m1), key(m0)),
        );
        let m2 =
          apply(m1, Globals(UpdateVisibleRows(Some(rows(30, 70)))));
        let m3 = apply(m2, undo);
        check(
          string,
          "undo went back to the first slide",
          key(m0),
          key(m3),
        );
        check(
          bool,
          "undo reset the range",
          true,
          Option.is_none(m3.current.globals.live.visible_rows),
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
        let m2 = apply(m1, pin);
        let m3 = apply(m2, focus_action(TogglePin([Haz3lcore.Id.mk()])));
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
          stack: call,
          is_call: false,
        };
        let m3 = apply(m2, focus_action(Capture(capture)));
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
        let m2 = apply(m1, Globals(ActiveEditor(Probe(Pin(call)))));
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
        let m2 = apply(m1, focus_action(MoveTo([])));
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
        let m4 = shift_escape(m3);
        check(int, "pushed nothing", n, undo_len(m4));
      },
    ),
    test_case(
      "Shift+Esc to unpin leaves one undo step, which re-pins",
      `Quick,
      () => {
        let m1 = with_probe();
        let m2 = apply(m1, pin);
        let m4 = shift_escape(m2);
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
        let changed =
          switch (probe_action(m1, ToggleAutoRich)) {
          | Project(SetModel(_, _, model, _)) => model
          | _ => fail("expected a new model")
          };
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
      "Focusing a probe moves the caret to it and is no undo step",
      `Quick,
      () => {
        let m0 = apply(with_probe(), insert("+ 2"));
        let zipper = (m: History.Model.t) =>
          Page.Update.get_editor(m.current).editor.state.zipper;
        let (probe, _) = List.hd_exn(zipper(m0).refractors.manuals);
        let on_probe = m =>
          Haz3lcore.Indicated.index(zipper(m))
          |> Option.exists(~f=Haz3lcore.Id.equal(probe));
        check(bool, "the caret starts elsewhere", false, on_probe(m0));
        let m1 =
          apply(
            m0,
            Globals(ActiveEditor(Project(Focus(0, Probe, None)))),
          );
        check(bool, "then on the probe", true, on_probe(m1));
        check(int, "with no new undo step", undo_len(m0), undo_len(m1));
      },
    ),
    test_case(
      "undo and redo return the keyboard focus to the probe",
      `Quick,
      () => {
        module Js = Js_of_ocaml.Js;
        let element = (cls, fields) => {
          let has = c => Js.bool(String.equal(Js.to_string(c), cls));
          let class_list =
            Js.Unsafe.obj([|
              ("contains", Js.Unsafe.inject(Js.wrap_callback(has))),
            |]);
          Js.Unsafe.obj(
            Array.of_list([
              ("classList", Js.Unsafe.inject(class_list)),
              ...fields,
            ]),
          );
        };
        let focuses = ref(0);
        let probe =
          element(
            "live-offside",
            [
              ("id", Js.Unsafe.inject(Js.string("the-probe"))),
              (
                "focus",
                Js.Unsafe.inject(Js.wrap_callback(() => incr(focuses))),
              ),
            ],
          );
        let fold =
          element(
            "fold-head",
            [("closest", Js.Unsafe.inject(Js.wrap_callback(_ => probe)))],
          );
        let elsewhere = element("sidebar", []);
        /* another cell that draws the probe is before the selected one */
        let double = element("live-offside", []);
        let by_id = _ => double;
        let find = selector =>
          String.equal(
            Js.to_string(selector),
            ".code-editor.selected [id='the-probe']",
          )
            ? probe : Js.Unsafe.inject(Js.null);
        let focus_on = el =>
          Js.Unsafe.set(FakePage.document(), "activeElement", el);
        /* an action with the focus on [from]; the next render finds it on
           [now], and focuses the probe this many times */
        let act = (~from, ~now, m, action) => {
          focus_on(from);
          let m = apply(m, action);
          focus_on(now);
          focuses := 0;
          ignore(Haz3lcore.FocusEffect.execute(): bool);
          (m, focuses^);
        };
        let m0 = with_probe();
        FakePage.with_props(
          FakePage.document(),
          [
            ("activeElement", Js.Unsafe.inject(Js.null)),
            ("getElementById", Js.Unsafe.inject(Js.wrap_callback(by_id))),
            ("querySelector", Js.Unsafe.inject(Js.wrap_callback(find))),
          ],
          () => {
            let on = (msg, from) => {
              let step =
                probe_local(m0, SetFold(fold_key(Some(0)), false));
              let (m1, _) = act(~from, ~now=from, m0, step);
              check(int, msg ++ ": a step", undo_len(m0) + 1, undo_len(m1));
              let (_, n) = act(~from=elsewhere, ~now=elsewhere, m1, undo);
              check(int, msg ++ ": undo focuses the probe", 1, n);
              let (_, n) = act(~from=elsewhere, ~now=fold, m1, undo);
              check(int, msg ++ ": but leaves its fold the focus", 0, n);
              let (m3, _) = act(~from=probe, ~now=probe, m1, undo);
              let (_, n) = act(~from=elsewhere, ~now=elsewhere, m3, redo);
              check(int, msg ++ ": redo focuses the probe", 1, n);
            };
            on("from the probe", probe);
            on("from its fold", fold);
          },
        );
      },
    ),
    test_case(
      "a drag of a probe drawer's sizes is one undo step",
      `Quick,
      () => {
        let m0 = with_probe();
        let steps = undo_len;
        let sizes = m => (
          probe(m).drawer_rows,
          probe(m).drawer_width,
          probe(m).sample_widths,
        );
        let check_sizes =
          check(triple(option(int), option(int), list(pair(int, int))));
        let m1 = drag(m0, Rows, [14, 13, 12]);
        check(int, "the edge", steps(m0) + 1, steps(m1));
        let m2 = drag(m1, Width(Probe), [60, 50]);
        check(int, "then the width", steps(m1) + 1, steps(m2));
        check_sizes("both", (Some(12), Some(50), []), sizes(m2));
        let m3 = drag(m2, Width(Sample(7)), [40, 30]);
        check(int, "then a sample's width", steps(m2) + 1, steps(m3));
        check_sizes("all", (Some(12), Some(50), [(7, 30)]), sizes(m3));
        let u = apply(m3, undo);
        check_sizes("undo", (Some(12), Some(50), []), sizes(u));
        let u = apply(u, undo);
        check_sizes("again", (Some(12), None, []), sizes(u));
        /* through the default height, and back */
        let back = drag(m0, Rows, [14, 15, 16, 20, 15]);
        check(int, "back where it began", steps(m0), steps(back));
        check_sizes("no size", (None, None, []), sizes(back));
        let back = drag(m2, Width(Sample(7)), [40, 50]);
        check(int, "a sample too", steps(m2), steps(back));
        check_sizes("without its own", sizes(m2), sizes(back));
        /* back in two steps, so that Shift+Esc has nothing to do */
        List.iter(
          [(Rows, 12, 15), (Width(Probe), 84, 80)],
          ~f=((size, n, usual)) => {
            let back = drag(drag(m0, size, [n]), size, [usual]);
            check(int, "two steps", steps(m0) + 2, steps(back));
            check_sizes("no trace", (None, None, []), sizes(back));
            check(
              int,
              "Shift+Esc",
              steps(back),
              steps(shift_escape(back)),
            );
          },
        );
        /* two moves before a render: the second acts on the model from before
           the first */
        let id = Haz3lcore.Id.mk();
        let twice =
          List.fold([14, 15], ~init=m0, ~f=(m, n) =>
            apply(m, probe_local(~drag=id, m0, resize(Rows, n)))
          );
        check(int, "back within a frame", steps(m0), steps(twice));
        /* a key while the button is held */
        let held =
          List.fold(
            [
              (Some(id), resize(Rows, 12)),
              (None, SetFold(fold_key(Some(0)), true)),
              (Some(id), resize(Rows, 11)),
            ],
            ~init=m0,
            ~f=(m, (drag, a)) =>
            apply(m, probe_local(~drag?, m, a))
          );
        let u = apply(held, undo);
        check(
          pair(option(int), int),
          "undo the rest of the drag, but not the fold",
          (Some(12), 1),
          (probe(u).drawer_rows, List.length(probe(u).folds)),
        );
        let u = apply(u, undo);
        check(
          pair(option(int), int),
          "then the fold",
          (Some(12), 0),
          (probe(u).drawer_rows, List.length(probe(u).folds)),
        );
        /* undo and redo while the button is held, back to a step of the drag:
           the next move is a step after it */
        let move = (m, n) =>
          apply(m, probe_local(~drag=id, m, resize(Rows, n)));
        let fold = m =>
          apply(m, probe_local(m, SetFold(fold_key(None), true)));
        List.iter(
          [
            ("undo", apply(fold(move(m0, 12)), undo)),
            ("redo", apply(apply(move(m0, 12), undo), redo)),
          ],
          ~f=((msg, back)) => {
            check(
              int,
              msg ++ ": at the drag's step",
              steps(m0) + 1,
              steps(back),
            );
            let on = move(back, 11);
            check(int, msg ++ ": a step more", steps(m0) + 2, steps(on));
            check_sizes(
              msg ++ ": back to where it was",
              (Some(12), None, []),
              sizes(apply(on, undo)),
            );
          },
        );
        let reset = shift_escape(m3);
        check_sizes("Shift+Escape", (None, None, []), sizes(reset));
        check_sizes("undone", sizes(m3), sizes(apply(reset, undo)));
      },
    ),
    test_case(
      "from the pointer to undo: a drag of the drawer's edge is one step",
      `Quick,
      () => {
        let m0 = with_probe();
        let m = ref(apply(m0, probe_local(m0, SetDrawerMode(true))));
        let before = m^;
        let edge = () =>
          Test_ProbeDrawer.projector_node(
            ~inject=
              action => {
                m := apply(m^, Globals(ActiveEditor(action)));
                Ui_effect.Ignore;
              },
            probe_projector(m^),
            {
              ...Test_ProbeDrawer.(probe([tall_text(20)])),
              id: probe_projector(m^).id,
            },
          )
          |> Virtual_dom_test_helpers.Node_helpers.select_first_exn(
               ~selector=".drawer-edge",
             );
        Test_ProbeDrawer.drag_edge(edge, [140., 120., 100., 80., 50.]);
        check(option(int), "rows", Some(5), probe(m^).drawer_rows);
        check(int, "one step", undo_len(before) + 1, undo_len(m^));
        check(
          option(int),
          "undone",
          None,
          probe(apply(m^, undo)).drawer_rows,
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
  ]
  @ unique_after_history
  @ undo_is_a_list_of_states,
);
