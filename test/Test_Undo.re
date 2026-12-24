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

let apply = (model: History.Model.t, action: Page.Update.t): History.Model.t =>
  History.Update.update(
    ~import_log=_ => (),
    ~get_log_and=_ => (),
    ~schedule_action=_ => (),
    action,
    model,
  ).
    model;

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
let sidebar_shown = (m: History.Model.t) =>
  SidebarModel.Settings.current(~mode=Scratch, settings_of(m).sidebar).show;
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
    tuple([
      tup_label(
        label("Edit"),
        tuple([
          tup_label(
            label("Undo"),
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
   exercises or tutorials, open at `cur_tutorial`. */
let import_json =
    (
      ~cur_tutorial=TutorialsMode.StoreTutorialKey.default(),
      ~scratch=?,
      settings: Settings.t,
    )
    : string => {
  let data: Export.all = {
    settings: Settings.Store.serialize(settings),
    explainThisModel: ExplainThisModel.Store.serialize(ExplainThisModel.init),
    scratch:
      switch (scratch) {
      | Some(s) => s
      | None =>
        ScratchMode.Persist.export_all(
          "scratch",
          ~default_current=0,
          ~default_names=["Scratch"],
        )
      },
    documentation: "",
    exercise:
      ExercisesMode.Store.sexp_of_exercise_export({
        cur_exercise: ExercisesMode.StoreExerciseKey.default(),
        exercise_data: [],
      })
      |> Sexplib.Sexp.to_string,
    tutorial:
      TutorialsMode.Store.sexp_of_exercise_export({
        cur_exercise: cur_tutorial,
        exercise_data: [],
      })
      |> Sexplib.Sexp.to_string,
    log: "",
  };
  data |> Export.yojson_of_all |> Yojson.Safe.to_string;
};

let title_case = (label, spec, rename, toggle_editing) =>
  test_case(
    label,
    `Quick,
    () => {
      let title = (m: History.Model.t) =>
        switch (m.current.editors) {
        | Exercises(exercises) =>
          switch (ExercisesMode.Model.get_current(exercises)) {
          | Code(ex) => ex.editors.title
          | Derivation(ex) => ex.editors.title
          | Theorem(ex) => ex.title
          }
        | Scratch(_)
        | Documentation(_)
        | Tutorial(_)
        | Config(_) => fail("expected exercise mode")
        };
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
      let unchanged = apply(restored, rename(title(restored)));
      check(
        int,
        "same title: no entry",
        undo_len(restored),
        undo_len(unchanged),
      );
      check(int, "same title: redo kept", 1, redo_len(unchanged));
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
/* The stack is never checked against samples during update. */
let call_stack: Language.CallStack.t = [
  {
    id: Haz3lcore.Id.mk(),
    name: Some("f"),
    fn_def_id: None,
  },
];
let pin: Page.Update.t = focus_action(TogglePin(call_stack, None));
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

/* The ways a slide can leave the page. Each starts with a reply that no
   autosave has seen, on the current slide, which has another before it when
   `two` is set; `run` leaves that way and comes back. */
let ways_out:
  list((string, bool, (History.Model.t, Haz3lcore.Id.t) => History.Model.t)) = {
  let go = (actions: list(Page.Update.t), m) =>
    List.fold(actions, ~init=m, ~f=apply);
  let delete: Page.Update.t = Editors(Scratch(DeleteSlide));
  let add: Page.Update.t = Editors(Scratch(AddSlide));
  let rename: Page.Update.t = Editors(Scratch(RenameSlide));
  let to_scratch: Page.Update.t = Editors(SwitchMode(Scratch));
  let to_doc: Page.Update.t = Editors(SwitchMode(Documentation));
  let back = (actions, m, _) => go(actions, m);
  /* a reload would find only what is stored */
  let stored = (actions, m, _) => {
    let name = (m: History.Model.t) =>
      switch (m.current.editors) {
      | Scratch(s) => List.nth_exn(s.scratchpads, s.current).name
      | Documentation(_)
      | Tutorial(_)
      | Exercises(_)
      | Config(_) => fail("expected scratch mode")
      };
    let left = go(actions, m);
    let after =
      ScratchMode.Persist.load_agent("scratch", name(m))
      |> Option.value(~default=Agent.Persistent.persist(Agent.Utils.init()))
      |> Agent.Persistent.unpersist;
    with_editors(
      left,
      Scratch({
        current: 0,
        scratchpads: [
          {
            name: name(m),
            dormant: false,
            kind:
              Code({
                editor: scratchpad_of(m).editor,
                agent: after,
              }),
          },
        ],
      }),
    );
  };
  [
    ("switching slides", true, stored([Editors(Scratch(SwitchSlide(0)))])),
    ("deleting a slide", true, back([delete, undo])),
    ("deleting the only slide", false, back([delete, undo])),
    (
      "deleting the only, renamed slide",
      false,
      back([rename, delete, undo]),
    ),
    (
      "deleting a slide and adding one of its name",
      true,
      back([delete, add, undo, undo]),
    ),
    (
      "deleting a slide and undoing it from another mode",
      false,
      back([delete, to_doc, to_scratch, undo, undo, undo]),
    ),
    ("renaming a slide", false, back([rename, to_doc, to_scratch])),
    ("switching the mode", false, back([to_doc, to_scratch])),
    (
      "showing a config slide",
      false,
      back([Editors(ShowConfig(Shortcuts)), to_scratch]),
    ),
    ("undoing a switch of the mode", false, back([to_doc, undo])),
    (
      "redoing the addition of a slide",
      false,
      (m, _) => {
        /* the reply is on the added slide */
        let added = go([add], m);
        let id = chat_id(added);
        let added = go([assistant(llm_reply("Hello", id))], added);
        let restored = go([undo, redo], added);
        check(bool, "on the added slide", true, says(restored, id, "Hello"));
        go([undo], restored);
      },
    ),
    (
      "redoing a switch of the mode",
      false,
      (m, id) => {
        let back = go([to_doc, undo], m);
        let back = go([assistant(llm_reply("Later", id))], back);
        let again = go([redo, undo], back);
        check(bool, "the later reply", true, says(again, id, "Later"));
        again;
      },
    ),
    (
      "redoing a deletion and undoing it again",
      true,
      back([delete, undo, redo, undo]),
    ),
  ];
};

let way_out_tests =
  List.map(ways_out, ~f=((label, two, run)) =>
    test_case(
      "a chat survives " ++ label,
      `Quick,
      () => {
        let saved = HazelDB.cache^;
        HazelDB.cache := Util.Maps.StringMap.empty;
        module Js = Js_of_ocaml.Js;
        let global = Js.Unsafe.global;
        let confirm: Js.Unsafe.any = Js.Unsafe.get(global, "confirm");
        let prompt: Js.Unsafe.any = Js.Unsafe.get(global, "prompt");
        Js.Unsafe.set(global, "confirm", Js.wrap_callback(_ => Js._true));
        Js.Unsafe.set(
          global,
          "prompt",
          Js.wrap_callback((_, _) => Js.string("Renamed")),
        );
        Exn.protect(
          ~finally=
            () => {
              HazelDB.cache := saved;
              Js.Unsafe.set(global, "confirm", confirm);
              Js.Unsafe.set(global, "prompt", prompt);
            },
          ~f=
            () => {
              let m = mk_model();
              let m = two ? apply(m, Editors(Scratch(AddSlide))) : m;
              let m = apply(apply(m, insert("1")), Save);
              let id = chat_id(m);
              let m = apply(m, assistant(llm_reply("Hello", id)));
              check(bool, "replied", true, says(run(m, id), id, "Hello"));
            },
        );
      },
    )
  );

/* An import replaces the chats, so the page it replaces must not be stored
   over the file's. */
let import_way_out_test =
  test_case(
    "an import's chats are not written over by the page it replaces",
    `Quick,
    () => {
      let saved = HazelDB.cache^;
      HazelDB.cache := Util.Maps.StringMap.empty;
      Exn.protect(
        ~finally=() => HazelDB.cache := saved,
        ~f=
          () => {
            let m = apply(apply(mk_model(), insert("1")), Save);
            let m = apply(m, assistant(llm_reply("Hello", chat_id(m))));
            let theirs = Agent.Utils.init();
            let slide = (name, agent) =>
              ScratchMode.Scratchpad.{
                name,
                kind:
                  CodePersist({
                    editor:
                      Some(
                        CellEditor.Model.persist(scratchpad_of(m).editor),
                      ),
                    agent: Agent.Persistent.persist(agent),
                  }),
              };
            let persistent: ScratchMode.Model.persistent = (
              1,
              [
                slide("Scratchpad 1", theirs),
                slide("Imported 2", Agent.Utils.init()),
              ],
            );
            let scratch =
              persistent
              |> ScratchMode.Model.sexp_of_persistent
              |> Sexplib.Sexp.to_string;
            Editors.StoreMode.save(Scratch);
            let json = import_json(~scratch, settings_of(m));
            let imported = apply(m, Globals(FinishImportAll(Some(json))));
            let stored =
              ScratchMode.Persist.load_agent("scratch", "Scratchpad 1")
              |> Option.value_exn;
            let listed = () =>
              ScratchMode.Persist.load_meta("scratch")
              |> Option.map(~f=(meta: ScratchMode.Persist.slide_meta) =>
                   meta.names
                 );
            let theirs_listed = Some(["Scratchpad 1", "Imported 2"]);
            check(
              option(list(string)),
              "the file's list",
              theirs_listed,
              listed(),
            );
            let _ = apply(imported, undo);
            check(
              option(list(string)),
              "still listed after undo",
              theirs_listed,
              listed(),
            );
            check(
              bool,
              "the file's chat",
              true,
              Haz3lcore.Id.Map.mem(
                stored.chat_system.chat_map,
                theirs.chat_system.current,
              ),
            );
          },
      );
    },
  );

/* The slides of the Scratch or Documentation page: their names, and the
   current one's name, code and chat. */
let slides_of = (m: History.Model.t): ScratchMode.Model.t =>
  switch (m.current.editors) {
  | Scratch(s)
  | Documentation(s) => s
  | Tutorial(_)
  | Exercises(_)
  | Config(_) => fail("expected slides")
  };
let current_slide = (m: History.Model.t) => {
  let s = slides_of(m);
  List.nth_exn(s.scratchpads, s.current);
};
let current_chat = (m: History.Model.t) =>
  switch (current_slide(m).kind) {
  | Code({ agent, _ }) => agent.chat_system.current
  | Drv(_) => fail("expected code")
  };
let current_says = (m: History.Model.t, id, content) =>
  switch (current_slide(m).kind) {
  | Code({ agent, _ }) =>
    Haz3lcore.Id.Map.mem(agent.chat_system.chat_map, id)
    && ChatSystem.Utils.find_chat(id, agent.chat_system)
    |> Chat.Utils.linearize
    |> List.exists(~f=(msg: Message.Model.t) =>
         String.equal(msg.content, content)
       )
  | Drv(_) => false
  };

/* Runs with empty storage, and with the slide dialogs answered: yes, and
   "Renamed". */
let with_slide_dialogs = f => {
  let saved = HazelDB.cache^;
  HazelDB.cache := Util.Maps.StringMap.empty;
  module Js = Js_of_ocaml.Js;
  let global = Js.Unsafe.global;
  let confirm: Js.Unsafe.any = Js.Unsafe.get(global, "confirm");
  let prompt: Js.Unsafe.any = Js.Unsafe.get(global, "prompt");
  Js.Unsafe.set(global, "confirm", Js.wrap_callback(_ => Js._true));
  Js.Unsafe.set(
    global,
    "prompt",
    Js.wrap_callback((_, _) => Js.string("Renamed")),
  );
  Exn.protect(
    ~finally=
      () => {
        HazelDB.cache := saved;
        Js.Unsafe.set(global, "confirm", confirm);
        Js.Unsafe.set(global, "prompt", prompt);
      },
    ~f,
  );
};

/* Leaves for another mode and comes back, with no autosave in between. */
let leave_and_return = (m: History.Model.t) => {
  let (here, there): (EditorMode.t, EditorMode.t) =
    switch (Editors.Model.mode_of(m.current.editors)) {
    | Documentation => (Documentation, Scratch)
    | Scratch
    | Tutorial
    | Exercises
    | Config => (Scratch, Documentation)
    };
  apply(apply(m, Editors(SwitchMode(there))), Editors(SwitchMode(here)));
};

/* The stored slide list is read before the next autosave, so it has to follow
   every change of the page's. */
let slide_list_tests =
  List.map(
    [
      ("adding", [], Page.Update.Editors(Scratch(AddSlide))),
      ("renaming", [], Editors(Scratch(RenameSlide))),
      (
        "deleting",
        [Page.Update.Editors(Scratch(AddSlide))],
        Editors(Scratch(DeleteSlide)),
      ),
      ("deleting the only", [], Editors(Scratch(DeleteSlide))),
    ],
    ~f=((label, before, action)) =>
    test_case(
      "a mode switch straight after " ++ label ++ " a slide keeps the slides",
      `Quick,
      () =>
      with_slide_dialogs(() => {
        let m = List.fold(before, ~init=mk_model(), ~f=apply);
        let m = apply(apply(m, insert("1")), Save);
        let m = apply(m, action);
        let back = leave_and_return(m);
        check(
          list(string),
          "names",
          ScratchMode.Model.scratchpad_names(slides_of(m)),
          ScratchMode.Model.scratchpad_names(slides_of(back)),
        );
        check(string, "code", text_of(m), text_of(back));
      })
    )
  );

/* The reply is under the new name and the stored list had the old one, so undo
   took the old name's chat, and the next autosave kept it. */
let renamed_reply_test =
  test_case(
    "a reply after a rename survives undoing a switch of the mode", `Quick, () =>
    with_slide_dialogs(() => {
      let m = apply(apply(mk_model(), insert("1")), Save);
      let m = apply(m, Editors(Scratch(RenameSlide)));
      let id = current_chat(m);
      let m = apply(m, assistant(llm_reply("Hello", id)));
      let back = apply(apply(m, Editors(SwitchMode(Documentation))), undo);
      check(string, "name", "Renamed", current_slide(back).name);
      check(bool, "reply", true, current_says(back, id, "Hello"));
      let reloaded = leave_and_return(apply(back, Save));
      check(bool, "reply saved", true, current_says(reloaded, id, "Hello"));
    })
  );

let undo_rename_tests =
  List.map(
    [("Scratch", None), ("Documentation", Some(EditorMode.Documentation))],
    ~f=((label, mode)) =>
    test_case("undoing a rename in " ++ label, `Quick, () =>
      with_slide_dialogs(() => {
        let m =
          switch (mode) {
          | Some(mode) => apply(mk_model(), Editors(SwitchMode(mode)))
          | None => mk_model()
          };
        let m = apply(m, Save);
        let name = current_slide(m).name;
        let id = current_chat(m);
        let renamed = apply(m, Editors(Scratch(RenameSlide)));
        let renamed = apply(renamed, assistant(llm_reply("Hello", id)));
        /* the autosave that followed the reply */
        let undone = apply(apply(renamed, Save), undo);
        let check_slide = (step, expected, m) => {
          check(string, step ++ ": name", expected, current_slide(m).name);
          check(bool, step ++ ": reply", true, current_says(m, id, "Hello"));
        };
        check_slide("undo", name, undone);
        check_slide("leave and return", name, leave_and_return(undone));
        let redone = apply(undone, redo);
        check_slide("redo", "Renamed", redone);
        check_slide("leave and return", "Renamed", leave_and_return(redone));
      })
    )
  );

let tests = (
  "Undo",
  [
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
    test_case(
      "confirming an unchanged module name or prompt takes no undo step",
      `Quick,
      () => {
        let m = apply(mk_model(), set(InstructorMode));
        let settings = m.current.globals.settings;
        List.iter(
          ExerciseSettings.exercises,
          ~f=spec => {
            let exercise =
              ExercisesMode.Model.exercise_of_spec(
                ~settings,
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
            let (module_name, prompt) =
              switch (exercise) {
              | Code(e) => (e.editors.module_name, e.editors.prompt)
              | Derivation(e) => (e.editors.module_name, e.editors.prompt)
              | Theorem(e) => (e.module_name, e.prompt)
              };
            let confirm: list(Page.Update.t) =
              switch (exercise) {
              | Code(_) => [
                  Editors(
                    Exercises(
                      Exercise(Instructor(UpdateModuleName(module_name))),
                    ),
                  ),
                  Editors(
                    Exercises(Exercise(Instructor(UpdatePrompt(prompt)))),
                  ),
                ]
              | Derivation(_) => [
                  Editors(
                    Exercises(
                      Derivation(Instructor(UpdateModuleName(module_name))),
                    ),
                  ),
                  Editors(
                    Exercises(
                      Derivation(Instructor(UpdatePrompt(prompt))),
                    ),
                  ),
                ]
              | Theorem(_) => [
                  Editors(
                    Exercises(
                      TheoremExercise(
                        Instructor(UpdateModuleName(module_name)),
                      ),
                    ),
                  ),
                  Editors(
                    Exercises(
                      TheoremExercise(Instructor(UpdatePrompt(prompt))),
                    ),
                  ),
                ]
              };
            List.iter(confirm, ~f=a =>
              check(int, "no entry", undo_len(m), undo_len(apply(m, a)))
            );
          },
        );
      },
    ),
    title_case(
      "instructor code exercise renames are undoable",
      Ex_OddlyRecursive.exercise,
      title =>
        Editors(Exercises(Exercise(Instructor(UpdateTitle(title))))),
      Editors(Exercises(Exercise(Instructor(EditingTitle)))),
    ),
    title_case(
      "instructor derivation exercise renames are undoable",
      Ex_EvaluationDerivation.exercise,
      title =>
        Editors(Exercises(Derivation(Instructor(UpdateTitle(title))))),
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
      title =>
        Editors(
          Exercises(TheoremExercise(Instructor(UpdateTitle(title)))),
        ),
      Editors(Exercises(TheoremExercise(Instructor(EditingTitle)))),
    ),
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
      "panel toggles and settings applied on the user's behalf are not undoable",
      `Quick,
      () => {
        let m0 = mk_model();
        let m1 = apply(m0, insert("1"));
        let m2 = apply(m1, undo);
        let m3 =
          List.fold(
            ~init=m2,
            ~f=apply,
            [
              /* what Page.update schedules on entering a Probes lesson */
              set(ApplyAutoprobe(All)),
              set(SetShortcutOverrides([("Undo", None)])),
              set(Sidebar(ToggleShow)),
              set(ShowDebugPanel),
            ],
          );
        check(
          bool,
          "the settings did change",
          true,
          Haz3lcore.AutoProbe.equal(
            m3.current.globals.settings.autoprobe_mode,
            All,
          ),
        );
        check(int, "no undo entry pushed", 0, undo_len(m3));
        check(int, "redo stack preserved", 1, redo_len(m3));
      },
    ),
    test_case(
      "deliberate settings toggles and edits are still undoable",
      `Quick,
      () => {
        let m0 = mk_model();
        let m1 = apply(m0, set(Statics));
        check(int, "Statics toggle pushed an undo entry", 1, undo_len(m1));
        let m2 = apply(m1, undo);
        check(
          bool,
          "undo restores the Statics setting",
          m0.current.globals.settings.core.statics,
          m2.current.globals.settings.core.statics,
        );
        let m3 = apply(apply(m2, hover), insert("1"));
        check(int, "an edit after hover still pushes", 1, undo_len(m3));
        check(int, "and still clears redo", 0, redo_len(m3));
      },
    ),
    test_case(
      "auto-probe toolbar toggle and Cmd+P are not undoable and survive undo/redo",
      `Quick,
      () => {
        let m0 = mk_model();
        let t0 = text_of(m0);
        let m1 = apply(m0, insert("1"));
        let t1 = text_of(m1);
        let m2 = apply(m1, set(SetAutoprobe(All)));
        check(
          bool,
          "toolbar toggle set auto-probe to All",
          true,
          Haz3lcore.AutoProbe.equal(
            m2.current.globals.settings.autoprobe_mode,
            All,
          ),
        );
        check(
          int,
          "toolbar toggle did not push an undo entry",
          1,
          undo_len(m2),
        );
        let m3 = apply(m2, undo);
        check(
          string,
          "undo reverts the code edit, not the toolbar toggle",
          t0,
          text_of(m3),
        );
        check(
          bool,
          "undo leaves auto-probe mode at All",
          true,
          Haz3lcore.AutoProbe.equal(
            m3.current.globals.settings.autoprobe_mode,
            All,
          ),
        );
        check(int, "undo stack is empty", 0, undo_len(m3));
        check(int, "redo stack holds the edit", 1, redo_len(m3));
        /* Cmd+P (AutoprobeMode) is also non-undoable and preserves redo */
        let m4 = apply(m3, set(AutoprobeMode));
        check(
          bool,
          "Cmd+P toggled auto-probe to Off",
          true,
          Haz3lcore.AutoProbe.equal(
            m4.current.globals.settings.autoprobe_mode,
            Off,
          ),
        );
        check(int, "Cmd+P did not push an undo entry", 0, undo_len(m4));
        check(int, "Cmd+P preserved the redo stack", 1, redo_len(m4));
        let m5 = apply(m4, redo);
        check(string, "redo restores the code edit", t1, text_of(m5));
        check(
          bool,
          "redo keeps auto-probe Off as toggled while undone",
          true,
          Haz3lcore.AutoProbe.equal(
            m5.current.globals.settings.autoprobe_mode,
            Off,
          ),
        );
      },
    ),
    test_case(
      "ApplyAutoprobe after an edit survives undo and redo",
      `Quick,
      () => {
        /* Entering a Probes lesson dispatches ApplyAutoprobe(All). Undoing
           an edit made before lesson entry must undo the edit without
           rolling autoprobe_mode back to Off. */
        let m0 = mk_model();
        let t0 = text_of(m0);
        let m1 = apply(m0, insert("1"));
        let t1 = text_of(m1);
        let m2 = apply(m1, set(ApplyAutoprobe(All)));
        check(
          bool,
          "ApplyAutoprobe enabled auto-probe",
          true,
          Haz3lcore.AutoProbe.equal(
            m2.current.globals.settings.autoprobe_mode,
            All,
          ),
        );
        check(int, "ApplyAutoprobe pushed no undo entry", 1, undo_len(m2));
        let m3 = apply(m2, undo);
        check(string, "undo reverts the edit", t0, text_of(m3));
        check(
          bool,
          "undo leaves autoprobe_mode unchanged",
          true,
          Haz3lcore.AutoProbe.equal(
            m3.current.globals.settings.autoprobe_mode,
            All,
          ),
        );
        let m4 = apply(apply(m3, set(ApplyAutoprobe(Off))), redo);
        check(string, "redo restores the edit", t1, text_of(m4));
        check(
          bool,
          "redo keeps autoprobe_mode changed while undone",
          true,
          Haz3lcore.AutoProbe.equal(
            m4.current.globals.settings.autoprobe_mode,
            Off,
          ),
        );
      },
    ),
    test_case(
      "undo and redo reapply Probes defaults when the lesson changes",
      `Quick,
      () => {
        module Probes = Test_TutorialProbeSettings;
        Probes.with_settings((_, _) => {
          let m = mk_model();
          let make_lesson = name =>
            TutorialMode.Model.of_spec(
              ~settings=m.current.globals.settings.core,
              ~instructor_mode=false,
              Probes.lesson(name),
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
      "hover is not an edit and is not logged",
      `Quick,
      () => {
        let updated =
          settings_update(
            ~action=ExplainThis(SetHighlight(Hover(Haz3lcore.Id.mk()))),
            ~settings=Settings.Model.init,
          );
        check(bool, "not historic", false, updated.historic);
        check(
          bool,
          "not an edit (no autosave/recompute)",
          false,
          updated.is_edit,
        );
        check(bool, "not logged", false, updated.logged);
        let sidebar =
          settings_update(
            ~action=Sidebar(ToggleShow),
            ~settings=Settings.Model.init,
          );
        check(bool, "sidebar toggle not historic", false, sidebar.historic);
        check(bool, "sidebar toggle still autosaved", true, sidebar.is_edit);
      },
    ),
    test_case(
      "undo and redo keep panel state changed after the edit",
      `Quick,
      () => {
        let m0 = mk_model();
        let sidebar0 = sidebar_shown(m0);
        let m1 = apply(m0, insert("1"));
        let m2 =
          apply(apply(m1, set(Sidebar(ToggleShow))), set(ShowDebugPanel));
        let m3 = apply(m2, undo);
        check(
          bool,
          "undo did not roll the sidebar back",
          !sidebar0,
          sidebar_shown(m3),
        );
        check(
          bool,
          "undo did not roll the debug panel back",
          true,
          m3.current.globals.settings.show_debug_panel,
        );
        let m4 = apply(apply(m3, set(ShowDebugPanel)), redo);
        check(
          bool,
          "redo kept the debug panel as toggled while undone",
          false,
          m4.current.globals.settings.show_debug_panel,
        );
      },
    ),
    test_case(
      "full import undo and redo restore panel, probe, cap and core settings together",
      `Quick,
      () => {
        let saved = HazelDB.cache^;
        Exn.protect(
          ~finally=() => HazelDB.cache := saved,
          ~f=
            () => {
              Editors.StoreMode.save(Scratch);
              let m = mk_model();
              let imported =
                List.fold(
                  ~init=m,
                  ~f=apply,
                  [
                    set(Statics),
                    set(Sidebar(ToggleShow)),
                    set(SetAutoprobe(All)),
                    set(CapUndoStack),
                  ],
                )
                |> settings_of;
              let json = import_json(imported);
              let after =
                apply_with_scheduled(
                  m,
                  Globals(FinishImportAll(Some(json))),
                );
              let check_settings = (label, expected, m) =>
                check(
                  string,
                  label,
                  Settings.Store.serialize(expected),
                  Settings.Store.serialize(settings_of(m)),
                );
              check_settings("import took effect", imported, after);
              let restored = apply_with_scheduled(after, undo);
              check_settings(
                "undo restores all settings",
                settings_of(m),
                restored,
              );
              check_settings(
                "redo restores all settings",
                imported,
                apply_with_scheduled(restored, redo),
              );
            },
        );
      },
    ),
    test_case(
      "undo and redo keep stepper settings popover state",
      `Quick,
      () => {
        let m0 = mk_model();
        let m1 = apply(m0, insert("1"));
        let m2 = apply(m1, set(Evaluation(ShowSettings)));
        check(
          bool,
          "stepper settings popover opened",
          true,
          m2.current.globals.settings.core.evaluation.show_settings,
        );
        let m3 = apply(m2, undo);
        check(
          bool,
          "undo kept the stepper settings popover open",
          true,
          m3.current.globals.settings.core.evaluation.show_settings,
        );
        let m4 = apply(apply(m3, set(Evaluation(ShowSettings))), redo);
        check(
          bool,
          "redo kept the stepper settings popover closed",
          false,
          m4.current.globals.settings.core.evaluation.show_settings,
        );
      },
    ),
    test_case(
      "a Shortcuts worker result arriving after undo cannot overwrite the restored bindings",
      `Quick,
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
        check(int, "redo remains available", 1, redo_len(after));
        let redone = step(after, redo);
        let fresh = in_flight().request_id;
        check(bool, "redo restarted the evaluation", true, fresh != stale);
        check_bindings("fresh reply accepted", v1, reply(redone, fresh, v1));
      })
    ),
    test_case(
      "switching config slides drops the evaluation of the slide being left",
      `Quick,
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
      `Quick,
      () => {
        let overrides_t = list(pair(string, option(string)));
        let deliver_result = (result: Language.Exp.t): Page.Update.t =>
          Editors(
            Configuration(
              CellAction(
                ResultAction(
                  UpdateResult(
                    ResultOk({
                      result,
                      state: Language.EvaluatorState.empty,
                    }),
                  ),
                ),
              ),
            ),
          );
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
          |> (m => apply_with_scheduled(m, Editors(ShowConfig(Shortcuts))))
          |> (
            m =>
              apply_with_scheduled(
                m,
                MakeActive(Configuration(Cell(MainEditor))),
              )
          )
          |> (m => apply_with_scheduled(m, deliver_result(v0)));
        check(
          overrides_t,
          "initial evaluation sets shortcut_overrides",
          o0,
          m0.current.globals.settings.shortcut_overrides,
        );
        let undo0 = undo_len(m0);
        let m1 =
          m0
          |> (m => apply_with_scheduled(m, insert(" ")))
          |> (m => apply_with_scheduled(m, deliver_result(v1)));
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
        let m2 = apply_with_scheduled(m1, undo) |> calculate_with_scheduled;
        check(
          overrides_t,
          "undo restores pre-edit shortcut_overrides",
          o0,
          m2.current.globals.settings.shortcut_overrides,
        );
        let m3 = apply_with_scheduled(m2, redo) |> calculate_with_scheduled;
        check(
          overrides_t,
          "redo restores post-edit shortcut_overrides",
          o1,
          m3.current.globals.settings.shortcut_overrides,
        );
        /* ResetCurrent on the Shortcuts slide is also historic and must
           restore the pre-reset overrides on undo. */
        let m4 =
          m0
          |> (
            m =>
              apply_with_scheduled(m, Editors(Configuration(ResetCurrent)))
          )
          |> (m => apply_with_scheduled(m, deliver_result(v1)));
        check(
          overrides_t,
          "post-reset evaluation updated shortcut_overrides",
          o1,
          m4.current.globals.settings.shortcut_overrides,
        );
        let m5 = apply_with_scheduled(m4, undo) |> calculate_with_scheduled;
        check(
          overrides_t,
          "undo of ResetCurrent restores pre-reset shortcut_overrides",
          o0,
          m5.current.globals.settings.shortcut_overrides,
        );
      },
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
          Settings.Store.deserialize(blob, Settings.Model.init).explainThis.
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
        List.iter(
          ~f=
            ((label, action)) => {
              let u = flags(set(action));
              check(bool, label ++ " not historic", false, u.historic);
              check(bool, label ++ " autosaved", true, u.is_edit);
              check(bool, label ++ " logged", true, u.logged);
            },
          [
            ("SetAutoprobe", Settings.Update.SetAutoprobe(All)),
            ("AutoprobeMode", AutoprobeMode),
            ("ApplyAutoprobe", ApplyAutoprobe(All)),
          ],
        );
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
      "sidebar sub-actions are all non-undoable",
      `Quick,
      () => {
        let id = Haz3lcore.Id.mk();
        List.iter(
          ~f=
            action => {
              let u =
                settings_update(
                  ~action=Sidebar(action),
                  ~settings=Settings.Model.init,
                );
              check(bool, "not historic", false, u.historic);
              check(bool, "autosaved", true, u.is_edit);
            },
          [
            SidebarModel.Settings.ToggleShow,
            SwitchPanel(Probes),
            Problems(ToggleCollapsed("", Syntax)),
            Problems(ToggleEditorCollapsed("x")),
            Problems(ToggleFlat),
            Problems(ToggleExpanded(id)),
            ToggleDebugRaw,
            ToggleDebugExpanded("x"),
            ToggleWorkerEncoding(WorkerServer.Marshal),
            ToggleSettingsFolded("x"),
          ],
        );
      },
    ),
    test_case(
      "undo and redo restart an evaluation dropped on the way to Configuration",
      `Quick,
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
                  TutorialMode.Model.of_spec(
                    ~settings=settings.core,
                    ~instructor_mode=false,
                    Test_TutorialProbeSettings.lesson(
                      "Probes / Arithmetic and Holes",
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
            m.current.globals.settings_filter,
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
      "a reply between an edit and its undo stays, and redo still works",
      `Quick,
      () => {
        let m = apply(mk_model(), insert("1"));
        let id = chat_id(m);
        let replied = apply(m, assistant(llm_reply("Hello", id)));
        check(int, "no undo entry", undo_len(m), undo_len(replied));
        let undone = apply(replied, undo);
        check(
          bool,
          "the edit is undone",
          true,
          !String.equal(text_of(undone), "1"),
        );
        check(bool, "undo keeps the reply", true, says(undone, id, "Hello"));
        let redone = apply(undone, redo);
        check(string, "redo", "1", text_of(redone));
        check(bool, "redo keeps the reply", true, says(redone, id, "Hello"));
      },
    ),
    test_case(
      "a reply stays through undo from another mode",
      `Quick,
      () => {
        let saved = HazelDB.cache^;
        Exn.protect(
          ~finally=() => HazelDB.cache := saved,
          ~f=
            () => {
              let m = apply(mk_model(), insert("1"));
              let id = chat_id(m);
              let m = apply(m, assistant(llm_reply("Hello", id)));
              let away =
                apply(apply(m, Save), Editors(SwitchMode(Documentation)));
              let back = apply(away, undo);
              check(bool, "back in scratch", true, says(back, id, "Hello"));
              let undone = apply(back, undo);
              check(
                bool,
                "the edit is undone",
                true,
                !String.equal(text_of(undone), "1"),
              );
              check(bool, "and stays", true, says(undone, id, "Hello"));
            },
        );
      },
    ),
    test_case(
      "chats changed since the last autosave survive leaving the page",
      `Quick,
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
      "undo and redo save only chats, not stored slides or slide lists",
      `Quick,
      () => {
        let saved = HazelDB.cache^;
        HazelDB.cache := Util.Maps.StringMap.empty;
        Exn.protect(
          ~finally=() => HazelDB.cache := saved,
          ~f=
            () => {
              let scratch_names = (m: History.Model.t) =>
                switch (m.current.editors) {
                | Scratch(s) => ScratchMode.Model.scratchpad_names(s)
                | Documentation(_)
                | Tutorial(_)
                | Exercises(_)
                | Config(_) => fail("expected scratch mode")
                };
              /* Undoing AddSlide leaves the stored slide list without the undone slide. */
              let blank = mk_model();
              let m = apply(apply(blank, insert("1")), Save);
              let added = apply(m, Editors(Scratch(AddSlide)));
              let _undone = apply(added, undo);
              check(
                option(list(string)),
                "undo of AddSlide does not write the undone slide into meta",
                Some(scratch_names(m)),
                ScratchMode.Persist.load_meta("scratch")
                |> Option.map(~f=(meta: ScratchMode.Persist.slide_meta) =>
                     meta.names
                   ),
              );
              /* Redoing an import that opened Tutorial keeps the imported Scratch slides. */
              let first_name = List.hd_exn(scratch_names(m));
              let slide = (name, code) =>
                ScratchMode.Scratchpad.{
                  name,
                  kind:
                    CodePersist({
                      editor:
                        Some(
                          CellEditor.Model.persist(
                            scratchpad_of(apply(blank, insert(code))).
                              editor,
                          ),
                        ),
                      agent: Agent.Persistent.persist(Agent.Utils.init()),
                    }),
                };
              let imported_scratch: ScratchMode.Model.persistent = (
                0,
                [slide(first_name, "2"), slide("Imported 2", "3")],
              );
              let scratch =
                imported_scratch
                |> ScratchMode.Model.sexp_of_persistent
                |> Sexplib.Sexp.to_string;
              Editors.StoreMode.save(Tutorial);
              let json = import_json(~scratch, settings_of(m));
              let imported =
                apply(m, Globals(FinishImportAll(Some(json))));
              let redone = apply(apply(apply(imported, undo), Save), redo);
              let back = apply(redone, Editors(SwitchMode(Scratch)));
              check(string, "imported slide 1 code", "2", text_of(back));
              check(
                list(string),
                "imported slide list",
                [first_name, "Imported 2"],
                scratch_names(back),
              );
            },
        );
      },
    ),
    test_case(
      "redoing an import keeps dormant imported slides and live chats",
      `Quick,
      () => {
        let saved = HazelDB.cache^;
        HazelDB.cache := Util.Maps.StringMap.empty;
        Exn.protect(
          ~finally=() => HazelDB.cache := saved,
          ~f=
            () => {
              let scratch_names = (m: History.Model.t) =>
                switch (m.current.editors) {
                | Scratch(s) => ScratchMode.Model.scratchpad_names(s)
                | Documentation(_)
                | Tutorial(_)
                | Exercises(_)
                | Config(_) => fail("expected scratch mode")
                };
              let blank = mk_model();
              let two =
                apply(
                  apply(blank, insert("1")),
                  Editors(Scratch(AddSlide)),
                )
                |> (m => apply(m, Editors(Scratch(SwitchSlide(0)))));
              let (first_name, second_name) =
                switch (scratch_names(two)) {
                | [a, b, ..._] => (a, b)
                | []
                | [_] => fail("expected two scratchpads")
                };
              let slide = (name, code) =>
                ScratchMode.Scratchpad.{
                  name,
                  kind:
                    CodePersist({
                      editor:
                        Some(
                          CellEditor.Model.persist(
                            scratchpad_of(apply(blank, insert(code))).
                              editor,
                          ),
                        ),
                      agent: Agent.Persistent.persist(Agent.Utils.init()),
                    }),
                };
              let imported_scratch: ScratchMode.Model.persistent = (
                1,
                [slide(first_name, "100"), slide(second_name, "200")],
              );
              let scratch =
                imported_scratch
                |> ScratchMode.Model.sexp_of_persistent
                |> Sexplib.Sexp.to_string;
              let check_case = (label, pre_import) => {
                Editors.StoreMode.save(Scratch);
                let json = import_json(~scratch, settings_of(pre_import));
                let imported =
                  apply(pre_import, Globals(FinishImportAll(Some(json))));
                let undone = apply(imported, undo);
                let id = chat_id(undone);
                let chatted =
                  apply(
                    apply(undone, assistant(llm_reply("Between", id))),
                    Save,
                  );
                let redone = apply(chatted, redo);
                check(string, label ++ ": slide 2", "200", text_of(redone));
                let slide0 =
                  apply(redone, Editors(Scratch(SwitchSlide(0))));
                check(
                  string,
                  label ++ ": dormant slide 1 keeps imported code",
                  "100",
                  text_of(slide0),
                );
                check(
                  bool,
                  label ++ ": dormant slide 1 keeps live chat",
                  true,
                  says(slide0, id, "Between"),
                );
              };
              /* Different slide count */
              check_case("different names", apply(blank, insert("1")));
              /* Same slide names (dormancy still differs across redo) */
              check_case("same names", two);
            },
        );
      },
    ),
    test_case(
      "leaving a page stores nothing but chats",
      `Quick,
      () => {
        let saved = HazelDB.cache^;
        HazelDB.cache := Util.Maps.StringMap.empty;
        Exn.protect(
          ~finally=() => HazelDB.cache := saved,
          ~f=
            () => {
              /* a new slide, code and a chat, none of them autosaved */
              let m = apply(apply(mk_model(), insert("1")), Save);
              let m =
                apply(apply(m, Editors(Scratch(AddSlide))), insert("2"));
              let m = apply(m, assistant(llm_reply("Hello", chat_id(m))));
              List.iter(
                [
                  (
                    "switch of the mode",
                    Page.Update.Editors(SwitchMode(Documentation)),
                  ),
                  ("config slide", Editors(ShowConfig(Shortcuts))),
                  ("undo", undo),
                ],
                ~f=((label, leave): (string, Page.Update.t)) => {
                  let before = HazelDB.cache^;
                  let after = apply(m, leave) |> (_ => HazelDB.cache^);
                  let written =
                    Util.Maps.StringMap.to_alist(after)
                    |> List.filter(~f=((key, value)) =>
                         !
                           Option.equal(
                             String.equal,
                             Util.Maps.StringMap.find(before, key),
                             Some(value),
                           )
                       )
                    |> List.map(~f=fst);
                  check(
                    list(string),
                    label,
                    [],
                    List.filter(written, ~f=key =>
                      !String.is_suffix(key, ~suffix=":agent")
                    ),
                  );
                  HazelDB.cache := before;
                },
              );
            },
        );
      },
    ),
    test_case(
      "undo keeps the chats of the other slides",
      `Quick,
      () => {
        let switch_to = i => Page.Update.Editors(Scratch(SwitchSlide(i)));
        let m = apply(mk_model(), Editors(Scratch(AddSlide)));
        let second = scratchpad_of(m).agent.chat_system.current;
        let m = apply(m, insert("1"));
        let m = apply(m, assistant(llm_reply("Hello", second)));
        let m = apply(m, switch_to(0));
        let undone = apply(m, undo);
        check(
          bool,
          "undo returns to the second slide with its reply",
          true,
          says(undone, second, "Hello"),
        );
      },
    ),
    test_case(
      "a renamed slide keeps its chats through undo",
      `Quick,
      () => {
        let scratch = (m: History.Model.t) =>
          switch (m.current.editors) {
          | Scratch(s) => s
          | Documentation(_)
          | Tutorial(_)
          | Exercises(_)
          | Config(_) => fail("expected scratch mode")
          };
        let m = apply(mk_model(), insert("1"));
        let id = chat_id(m);
        let entry = ScratchMode.Model.without_chats(scratch(m));
        let live = scratch(apply(m, assistant(llm_reply("Hello", id))));
        let renamed = {
          ...live,
          scratchpads:
            List.map(live.scratchpads, ~f=s =>
              {
                ...s,
                name: s.name ++ " renamed",
              }
            ),
        };
        let restored =
          ScratchMode.Persist.with_present_chats(
            "scratch",
            ~live=Some(renamed),
            ~full_import=false,
            entry,
          );
        check(
          bool,
          "the reply is found under the old name",
          true,
          says(with_editors(m, Scratch(restored)), id, "Hello"),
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
      "undoing an import made in a Probes lesson keeps the user's auto-probe",
      `Quick,
      () => {
        module Probes = Test_TutorialProbeSettings;
        let saved = HazelDB.cache^;
        Exn.protect(
          ~finally=() => HazelDB.cache := saved,
          ~f=
            () =>
              Probes.with_settings((_, _) => {
                Editors.StoreMode.save(Scratch);
                let m = mk_model();
                let user = settings_of(m).autoprobe_mode;
                let lesson =
                  TutorialMode.Model.of_spec(
                    ~settings=settings_of(m).core,
                    ~instructor_mode=false,
                    Probes.lesson("Probes / Bonus - Sample Colors"),
                  );
                let auto = m => ref(settings_of(m).autoprobe_mode);
                let in_lesson =
                  apply_with_scheduled(
                    with_editors(
                      m,
                      Tutorial({
                        current: 0,
                        exercises: [lesson],
                      }),
                    ),
                    Start,
                  );
                Probes.check_settings(
                  "lesson",
                  auto(in_lesson),
                  All,
                  Many,
                  Hybrid,
                );
                let imported =
                  apply_with_scheduled(
                    in_lesson,
                    Globals(
                      FinishImportAll(Some(import_json(settings_of(m)))),
                    ),
                  );
                let undone = apply_with_scheduled(imported, undo);
                Probes.check_settings(
                  "undo re-enters the lesson",
                  auto(undone),
                  All,
                  Many,
                  Hybrid,
                );
                let left =
                  apply_with_scheduled(
                    undone,
                    Editors(SwitchMode(Scratch)),
                  );
                check(
                  bool,
                  "leaving restores the user's auto-probe",
                  true,
                  Haz3lcore.AutoProbe.equal(
                    settings_of(left).autoprobe_mode,
                    user,
                  ),
                );
              }),
        );
      },
    ),
    test_case(
      "an import that leaves a Probes lesson keeps the imported auto-probe",
      `Quick,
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
                        exercises: [lesson],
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
                let undone = apply_with_scheduled(imported, undo);
                let redone = apply_with_scheduled(undone, redo);
                check_auto("redone", Off, redone);
              }),
        );
      },
    ),
    test_case(
      "undoing an import that opened a Probes lesson keeps the user's auto-probe",
      `Quick,
      () => {
        module Probes = Test_TutorialProbeSettings;
        let saved = HazelDB.cache^;
        Exn.protect(
          ~finally=() => HazelDB.cache := saved,
          ~f=
            () =>
              Probes.with_settings((_, _) => {
                Editors.StoreMode.save(Tutorial);
                let m = apply(mk_model(), set(SetAutoprobe(All)));
                let other_lesson =
                  TutorialMode.Model.of_spec(
                    ~settings=settings_of(m).core,
                    ~instructor_mode=false,
                    List.find_exn(TutorialSettings.lessons, ~f=s =>
                      !Tutorial.is_probes_lesson(s)
                    ),
                  );
                let m =
                  apply_with_scheduled(
                    with_editors(
                      m,
                      Tutorial({
                        current: 0,
                        exercises: [other_lesson],
                      }),
                    ),
                    Start,
                  );
                let json =
                  import_json(
                    ~cur_tutorial=
                      Tutorial.id_of(
                        Probes.lesson("Probes / Arithmetic and Holes"),
                      ),
                    {
                      ...settings_of(m),
                      autoprobe_mode: Off,
                    },
                  );
                let imported =
                  apply_with_scheduled(
                    m,
                    Globals(FinishImportAll(Some(json))),
                  );
                Probes.check_settings(
                  "import opens the lesson",
                  ref(settings_of(imported).autoprobe_mode),
                  Off,
                  Single,
                  Simple,
                );
                let undone = apply_with_scheduled(imported, undo);
                check(
                  bool,
                  "undo restores the user's auto-probe",
                  true,
                  Haz3lcore.AutoProbe.equal(
                    settings_of(undone).autoprobe_mode,
                    All,
                  ),
                );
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
          FontMetrics.equal(m3.current.globals.font_metrics, fm),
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
          FontMetrics.equal(m5.current.globals.font_metrics, fm2),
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
        check(bool, "undo kept Cmd held", true, m3.current.globals.meta_down);
        /* Redo from the command palette, with Cmd released; the redo entry
           was taken with it held */
        let m4 = apply(m3, Globals(SetMetaDown(false)));
        let m5 = apply(m4, redo);
        check(
          bool,
          "redo kept Cmd released",
          false,
          m5.current.globals.meta_down,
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
          apply(mk_model(), Globals(UpdateVisibleRows(rows(0, 40))));
        let m1 = apply(m0, insert("1"));
        /* Scroll down: the snapshot still holds the old range */
        let m2 = apply(m1, Globals(UpdateVisibleRows(rows(30, 70))));
        let m3 = apply(m2, undo);
        check(
          bool,
          "undo kept the scrolled range",
          true,
          Option.equal(
            Globals.VisibleRows.equal,
            m3.current.globals.visible_rows,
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
          apply(mk_model(), Globals(UpdateVisibleRows(rows(0, 40))));
        /* Adding a slide is undoable and switches to the new slide */
        let m1 = apply(m0, Editors(Scratch(AddSlide)));
        check(
          bool,
          "switched to another slide",
          true,
          !String.equal(key(m1), key(m0)),
        );
        let m2 = apply(m1, Globals(UpdateVisibleRows(rows(30, 70))));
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
          Option.is_none(m3.current.globals.visible_rows),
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
        let m3 = apply(m2, focus_action(TogglePin(other, None)));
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
      "opening or closing a probe dropdown is not an undo step",
      `Quick,
      () => {
        let m1 = with_probe();
        let m2 = apply(m1, probe_local(m1, ToggleDropdown("d")));
        check(
          bool,
          "the model changed (repaint counter)",
          false,
          String.equal(probe_model(m1), probe_model(m2)),
        );
        let m3 = apply(m2, probe_local(m2, SetDropdown(None)));
        check(int, "pushed nothing", undo_len(m1), undo_len(m3));
        Haz3lcore.ProbeProj.Settings.reset_mode();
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
  ]
  @ way_out_tests
  @ [import_way_out_test, renamed_reply_test]
  @ slide_list_tests
  @ undo_rename_tests,
);
