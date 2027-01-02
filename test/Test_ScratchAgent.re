open Alcotest;

module SM = Web.ScratchMode;

let scratch_model = (): SM.Model.t => {
  current: 0,
  scratchpads: [
    SM.Scratchpad.blank_code("Scratchpad 1"),
    SM.Scratchpad.blank_code("Scratchpad 2"),
  ],
};

let update = (action: SM.Update.t, model: SM.Model.t): SM.Model.t =>
  SM.Update.update(
    ~schedule_action=_ => (),
    ~settings={
      ...Web.Settings.Model.init,
      core: {
        ...Web.Settings.Model.init.core,
        dynamics: false,
      },
    },
    ~is_documentation=false,
    action,
    model,
  ).
    model;

let chat_title = (agent: Web.Agent.Model.t): string =>
  Web.ChatSystem.Utils.find_chat(agent.chat_system.current, agent.chat_system).
    title;

let agent_of = (sp: SM.Scratchpad.t): Web.Agent.Model.t =>
  switch (sp.kind) {
  | Code({ agent, _ }) => agent
  | Drv(_) => fail("expected a code slide")
  };

/* Agent replies arrive asynchronously. One that arrives after you switched
   slides still belongs to the slide that asked: it used to land on the
   current slide instead, raising "Chat not found" for chat-addressed
   replies (dropping the reply and leaving the asking agent waiting). */
let agent_reply_follows_its_slide = () => {
  let model = scratch_model();
  let asker = List.nth_exn(model.scratchpads, 0);
  let chat = agent_of(asker).chat_system.current;
  let switched = update(SwitchSlide(1), model);
  let replied =
    update(
      AgentAction(
        asker.id,
        HandleChatNamingResponse("Greener comments", chat),
      ),
      switched,
    );
  check(
    string,
    "the reply lands on the slide that asked",
    "Greener comments",
    chat_title(agent_of(List.nth_exn(replied.scratchpads, 0))),
  );
  check(
    bool,
    "the current slide's agent is untouched",
    true,
    phys_equal(
      agent_of(List.nth_exn(replied.scratchpads, 1)),
      agent_of(List.nth_exn(switched.scratchpads, 1)),
    ),
  );
  check(int, "the current slide stays current", 1, replied.current);
};

/* A slide's id outlives a rename (routing by name would drop the reply)
   and a hydration (which swaps the placeholder for the loaded slide). */
let slide_id_is_stable = () => {
  let model = scratch_model();
  let asker = List.nth_exn(model.scratchpads, 0);
  let renamed: SM.Model.t = {
    ...model,
    scratchpads:
      Util.ListUtil.put_nth(
        0,
        {
          ...asker,
          name: "Renamed",
        },
        model.scratchpads,
      ),
  };
  let chat = agent_of(asker).chat_system.current;
  let replied =
    update(
      AgentAction(asker.id, HandleChatNamingResponse("Still mine", chat)),
      renamed,
    );
  check(
    string,
    "a reply finds its renamed slide",
    "Still mine",
    chat_title(agent_of(List.nth_exn(replied.scratchpads, 0))),
  );
  let dormant: SM.Model.t = {
    current: 1,
    scratchpads: [
      SM.Scratchpad.blank_code("Scratchpad 1"),
      SM.Scratchpad.dormant_code("Scratchpad never stored"),
    ],
  };
  let placeholder = List.nth_exn(dormant.scratchpads, 1);
  let hydrated =
    SM.Persist.hydrate_current(
      ~settings=Language.CoreSettings.on,
      "scratch",
      dormant,
    );
  let loaded = List.nth_exn(hydrated.scratchpads, 1);
  check(bool, "hydration loads the slide", false, loaded.dormant);
  check(
    bool,
    "hydration keeps the placeholder's id",
    true,
    Haz3lcore.Id.equal(placeholder.id, loaded.id),
  );
};

/* The slide that asked is gone: its reply is dropped rather than landing
   on whichever slide took its position. */
let agent_reply_to_deleted_slide_is_dropped = () => {
  let model = scratch_model();
  let asker = List.nth_exn(model.scratchpads, 0);
  let chat = agent_of(asker).chat_system.current;
  let deleted: SM.Model.t = {
    current: 0,
    scratchpads: List.tl_exn(model.scratchpads),
  };
  let replied =
    update(
      AgentAction(asker.id, HandleChatNamingResponse("Orphan", chat)),
      deleted,
    );
  check(
    bool,
    "the remaining slide is untouched",
    true,
    phys_equal(replied, deleted),
  );
};

/* A reply can change a slide you switched away from; saving persists it
   (the conversation and the editor) without waiting for you to return. */
let background_slide_persists = () => {
  let prefix = "scratch-agent-test";
  let model = scratch_model();
  let asker = List.nth_exn(model.scratchpads, 0);
  let chat = agent_of(asker).chat_system.current;
  let switched = update(SwitchSlide(1), model);
  SM.Persist.save_left(prefix, ~from=model, switched);
  let replied =
    update(
      AgentAction(asker.id, HandleChatNamingResponse("Saved away", chat)),
      switched,
    );
  let segment =
    Haz3lcore.Parser.to_zipper(~root=Exp, "1 + 2")
    |> Option.value_exn
    |> Haz3lcore.Zipper.zip;
  let edited =
    update(AgentAction(asker.id, LoadSegmentIntoEditor(segment)), replied);
  switch (List.hd_exn(edited.scratchpads).kind) {
  | Code({ editor, _ }) =>
    check(
      bool,
      "background program checked",
      false,
      Haz3lcore.Id.Map.is_empty(editor.editor.statics.info_map),
    )
  | Drv(_) => fail("expected code")
  };
  SM.Persist.save_left(prefix, ~from=switched, edited);
  let reloaded =
    SM.Persist.load_scratchpad(
      ~settings=Language.CoreSettings.on,
      prefix,
      asker.name,
    );
  check(
    string,
    "the reply's conversation is saved",
    "Saved away",
    chat_title(agent_of(reloaded)),
  );
  check(
    string,
    "the background slide's editor is saved",
    "1 + 2",
    switch (reloaded.kind) {
    | Code({ editor, _ }) => Web.CellEditor.Model.to_string(editor)
    | Drv(_) => fail("expected a code slide")
    },
  );
};

/* Run the actual batch and callbacks recorded by the Node worker stub. */
let finish_worker = () => {
  let latest = Option.value_exn(Web.WorkerClient.latest_request^);
  let batch = latest.request.batch;
  Web.WorkerClient.latest_request := None;
  latest.callbacks.on_ack(batch);
  List.iter(batch, ~f=((key, _)) =>
    latest.callbacks.on_stream(key, Language.IncrEval.empty_outbox)
  );
  latest.callbacks.on_result(
    List.map(batch, ~f=((key, request)) =>
      (key, WorkerServer.evaluate_sync(request))
    ),
  );
};

let hidden_results = (~undo, ()) => {
  let model = ref(scratch_model());
  let asker = List.hd_exn(model^.scratchpads);
  model := update(SwitchSlide(1), model^);
  let rec send = a => {
    model :=
      SM.Update.update(
        ~schedule_action=send,
        ~settings={
          ...Web.Settings.Model.init,
          core: Language.CoreSettings.on,
        },
        ~is_documentation=false,
        a,
        model^,
      ).
        model;
  };
  let segment =
    Haz3lcore.Parser.to_zipper(~root=Exp, "test true end")
    |> Option.value_exn
    |> Haz3lcore.Zipper.zip;
  if (undo) {
    let prior =
      Haz3lcore.Parser.to_zipper(~root=Exp, "1 + 2")
      |> Option.value_exn
      |> Haz3lcore.Zipper.zip;
    send(AgentAction(asker.id, LoadSegmentIntoEditor(prior)));
    finish_worker();
  };
  let before = model^;
  send(AgentAction(asker.id, LoadSegmentIntoEditor(segment)));
  if (undo) {
    model := before;
  } else {
    send(AddSlide);
  };
  finish_worker();
  if (undo) {
    check(
      bool,
      "restored slide unchanged",
      true,
      phys_equal(
        List.hd_exn(before.scratchpads),
        List.hd_exn(model^.scratchpads),
      ),
    );
  };
  switch (List.hd_exn(model^.scratchpads).kind) {
  | Code({ editor, _ }) =>
    check(
      option(int),
      "test count before switching back",
      undo ? Some(0) : Some(1),
      Option.map(Web.EvalResult.Model.test_results(editor.result), ~f=r =>
        r.total
      ),
    )
  | Drv(_) => fail("expected code")
  };
};

let dormant_reply = () => {
  let m = scratch_model();
  let sp = List.hd_exn(m.scratchpads);
  let chat = agent_of(sp).chat_system.current;
  let dormant: SM.Scratchpad.t = {
    ...SM.Scratchpad.dormant_code(sp.name),
    id: sp.id,
  };
  let restored: SM.Model.t = {
    current: 1,
    scratchpads: [dormant, List.nth_exn(m.scratchpads, 1)],
  };
  let after =
    update(
      AgentAction(sp.id, HandleChatNamingResponse("gone", chat)),
      restored,
    );
  check(bool, "placeholder left intact", true, phys_equal(restored, after));
};

/* Import recreates the slides, so the recorded panel has a different ID. */
let replay_timeline = () => {
  open Web;
  let panel = editors =>
    switch (AgentView.availability(editors)) {
    | Available(target) => target
    | Excluded(_) => fail("expected a code slide")
    };
  let segment =
    Haz3lcore.PersistentZipper.of_slide_text("12345")
    |> Haz3lcore.PersistentZipper.unpersist(~root=Exp)
    |> Haz3lcore.Zipper.zip;
  let entries = (time, mode, editors): Log.Entry.s => {
    let target = panel(editors);
    [
      (time, Editors(SwitchMode(mode))),
      (
        time +. 1.,
        Editors(target.action(LoadTimelineSegment(segment, 2))),
      ),
      (time +. 2., Editors(target.action(RestoreOriginal))),
      (
        time +. 3.,
        Editors(target.action(SetToolEnabled("expand", false))),
      ),
      (
        time +. 4.,
        Editors(target.action(SetToolsInCategoryEnabled("View", true))),
      ),
      (
        time +. 5.,
        Editors(target.action(ToggleToolsViewExpanded("View"))),
      ),
      (
        time +. 6.,
        Editors(
          target.action(ChatSystemAction(SaveTextBoxContent("draft"))),
        ),
      ),
    ];
  };
  let actions =
    entries(1., Scratch, Scratch(scratch_model()))
    @ entries(8., Documentation, Documentation(scratch_model()));
  let log = Log.Entry.sexp_of_s(actions) |> Sexplib.Sexp.to_string;
  let data =
    Export.export_all(
      ~settings=Settings.Model.init.core,
      ~instructor_mode=false,
      ~log,
    )
    |> Yojson.Safe.to_string;
  let step = (a, m) =>
    Logged.Update.update(
      ~import_log=_ => (),
      ~get_log_and=_ => (),
      ~schedule_action=_ => (),
      Globals(Log(a)),
      m,
    ).
      model;
  let replay = step(FinishImport(Some(data)), Logged.Model.load());
  let check_edit = (mode, m) => {
    let before = step(NextLog, m);
    let after = step(NextLog, before);
    let editors = after.current.current.editors;
    check(
      bool,
      "mode",
      true,
      Poly.equal(Editors.Model.mode_of(editors), mode),
    );
    let target = panel(editors);
    check(
      string,
      "timeline editor",
      "12345",
      CellEditor.Model.to_string(target.editor),
    );
    check(
      option(int),
      "timeline node",
      Some(2),
      target.agent.active_timeline_node,
    );
    let restored = step(NextLog, after);
    let text = (m: Logged.Model.t) =>
      CellEditor.Model.to_string(panel(m.current.current.editors).editor);
    check(string, "restore original", text(before), text(restored));
    let tools = (m: Logged.Model.t) =>
      panel(m.current.current.editors).agent;
    let disabled = step(NextLog, restored);
    let enabled = step(NextLog, disabled);
    let expanded = step(NextLog, enabled);
    let off = m =>
      List.mem(
        tools(m).prompting.disabled_tool_names,
        "expand",
        ~equal=String.equal,
      );
    check(bool, "disable one tool", true, off(disabled));
    check(bool, "enable category", false, off(enabled));
    check(
      list(string),
      "expand category",
      ["View"],
      tools(expanded).tools_view_expanded,
    );
    let draft = step(NextLog, expanded);
    check(
      string,
      "restore draft",
      "draft",
      tools(draft).chat_system.ui.current_text_box_content,
    );
    draft;
  };
  let done_ = replay |> check_edit(Scratch) |> check_edit(Documentation);
  check(int, "all entries replayed", 0, List.length(done_.future_log));
};

let background_stream = () => {
  let prefix = "scratch-stream";
  let model = scratch_model();
  let first = List.hd_exn(model.scratchpads);
  let agent = agent_of(first);
  let busy = {
    ...agent,
    awaiting_response: Some(agent.chat_system.current),
    main_llm_seq: 1,
  };
  let kind: SM.Scratchpad.kind =
    switch (first.kind) {
    | Code(slide) =>
      Code({
        ...slide,
        agent: busy,
      })
    | Drv(_) => fail("expected code")
    };
  let from = {
    ...model,
    scratchpads: [
      {
        ...first,
        kind,
      },
      ...List.tl_exn(model.scratchpads),
    ],
  };
  let away = update(SwitchSlide(1), from);
  SM.Persist.save_left(prefix, ~from, away);
  let stored = () =>
    Web.HazelDB.kv_get(SM.Persist.slide_key(prefix, first.name))
    |> Option.value_exn;
  let before = stored();
  let after =
    update(
      AgentAction(
        first.id,
        StreamDelta(agent.chat_system.current, 1, "a", ""),
      ),
      away,
    );
  SM.Persist.save_left(prefix, ~from=away, after);
  check(
    string,
    "chunk received",
    "a",
    agent_of(List.hd_exn(after.scratchpads)).pending_assistant_content,
  );
  check(bool, "same serialized editor", true, phys_equal(before, stored()));
};

let worker_saves = () => {
  let prefix = "scratch-worker";
  let model = scratch_model();
  let first = List.hd_exn(model.scratchpads);
  let away = update(SwitchSlide(1), model);
  SM.Persist.save_left(prefix, ~from=model, away);
  let segment =
    Haz3lcore.Parser.to_zipper(~root=Exp, "test true end")
    |> Option.value_exn
    |> Haz3lcore.Zipper.zip;
  let m = ref(away);
  let rec send = action => {
    let before = m^;
    m :=
      SM.Update.update(
        ~schedule_action=send,
        ~is_documentation=false,
        ~settings={
          ...Web.Settings.Model.init,
          core: Language.CoreSettings.on,
        },
        action,
        before,
      ).
        model;
    SM.Persist.save_left(prefix, ~from=before, m^);
  };
  let stored = () =>
    Web.HazelDB.kv_get(SM.Persist.slide_key(prefix, first.name))
    |> Option.value_exn;
  let blank = stored();
  send(AgentAction(first.id, LoadSegmentIntoEditor(segment)));
  let edited = stored();
  check(bool, "saved the edit", false, String.equal(blank, edited));
  finish_worker();
  check(
    bool,
    "worker callbacks kept the stored editor",
    true,
    phys_equal(edited, stored()),
  );
};

let background_eval_leaves_stored_editor_alone = () => {
  let prefix = "scratch-eval-stream";
  let model = ref(scratch_model());
  let first = List.hd_exn(model^.scratchpads);
  let away = update(SwitchSlide(1), model^);
  model := away;
  let rec send = a => {
    model :=
      SM.Update.update(
        ~schedule_action=send,
        ~settings={
          ...Web.Settings.Model.init,
          core: Language.CoreSettings.on,
        },
        ~is_documentation=false,
        a,
        model^,
      ).
        model;
  };
  let segment =
    Haz3lcore.Parser.to_zipper(~root=Exp, "test true end")
    |> Option.value_exn
    |> Haz3lcore.Zipper.zip;
  send(AgentAction(first.id, LoadSegmentIntoEditor(segment)));
  let after_edit = model^;
  SM.Persist.save_left(prefix, ~from=away, after_edit);
  let stored = () =>
    Web.HazelDB.kv_get(SM.Persist.slide_key(prefix, first.name))
    |> Option.value_exn;
  let before = stored();
  let latest = Option.value_exn(Web.WorkerClient.latest_request^);
  let batch = latest.request.batch;
  Web.WorkerClient.latest_request := None;
  latest.callbacks.on_ack(batch);
  let after_ack = model^;
  check(
    bool,
    "StartStreamingEval updated the slide",
    false,
    phys_equal(after_edit, after_ack),
  );
  SM.Persist.save_left(prefix, ~from=after_edit, after_ack);
  check(
    bool,
    "StartStreamingEval leaves stored editor alone",
    true,
    phys_equal(before, stored()),
  );
  List.iter(batch, ~f=((key, _)) =>
    latest.callbacks.on_stream(key, Language.IncrEval.empty_outbox)
  );
  let after_stream = model^;
  check(
    bool,
    "MergeStreamingEval updated the slide",
    false,
    phys_equal(after_ack, after_stream),
  );
  SM.Persist.save_left(prefix, ~from=after_ack, after_stream);
  check(
    bool,
    "MergeStreamingEval leaves stored editor alone",
    true,
    phys_equal(before, stored()),
  );
  /* Toggling the stepper changes persisted state and must rewrite storage. */
  send(SlideResult(first.id, ToggleStepper));
  let after_stepper = model^;
  SM.Persist.save_left(prefix, ~from=after_stream, after_stepper);
  check(
    bool,
    "ToggleStepper writes updated slide",
    false,
    phys_equal(before, stored()),
  );
};

let reset_keeps_background_eval = () => {
  let model = scratch_model();
  let first = List.hd_exn(model.scratchpads);
  let away = update(SwitchSlide(1), model);
  let segment =
    Haz3lcore.Parser.to_zipper(~root=Exp, "test true end")
    |> Option.value_exn
    |> Haz3lcore.Zipper.zip;
  let m = ref(away);
  let rec send = action =>
    m :=
      SM.Update.update(
        ~schedule_action=send,
        ~is_documentation=false,
        ~settings={
          ...Web.Settings.Model.init,
          core: Language.CoreSettings.on,
        },
        action,
        m^,
      ).
        model;
  Web.WorkerClient.cancel();
  send(AgentAction(first.id, LoadSegmentIntoEditor(segment)));
  send(ResetCurrent);
  finish_worker();
  let results =
    switch (List.hd_exn(m^.scratchpads).kind) {
    | Code({ editor, _ }) => Web.EvalResult.Model.test_results(editor.result)
    | Drv(_) => None
    };
  check(
    option(int),
    "background slide still received its test result after resetting current slide",
    Some(1),
    Option.map(results, ~f=r => r.passing),
  );
};

let leaving_drv_after_worker_finish_reasks = () => {
  let model = scratch_model();
  let with_drv = update(AddDrvSlide, model);
  let drv_index = with_drv.current;
  let m = ref(with_drv);
  let rec send = action =>
    m :=
      SM.Update.update(
        ~schedule_action=send,
        ~is_documentation=false,
        ~settings={
          ...Web.Settings.Model.init,
          core: Language.CoreSettings.on,
        },
        action,
        m^,
      ).
        model;
  Web.WorkerClient.cancel();
  m :=
    SM.Update.calculate(
      ~settings=Language.CoreSettings.on,
      ~autoprobe_mode=Off,
      ~is_edited=false,
      ~schedule_action=send,
      m^,
    );
  let drv_asked = (m: SM.Model.t) =>
    switch (List.nth_exn(m.scratchpads, drv_index).kind) {
    | Drv(d) => d.cells.setup.result.asked
    | Code(_) => fail("expected derivation slide")
    };
  let first_id = Option.value_exn(drv_asked(m^));
  /* Simulate a worker response that cleared latest_request before SwitchSlide
     ran, leaving the reply action queued until after we left the derivation. */
  Web.WorkerClient.latest_request := None;
  send(SwitchSlide(0));
  check(
    bool,
    "left derivation's request is abandoned even after latest_request cleared",
    true,
    Web.WorkerClient.is_abandoned(first_id),
  );
  send(SwitchSlide(drv_index));
  m :=
    SM.Update.calculate(
      ~settings=Language.CoreSettings.on,
      ~autoprobe_mode=Off,
      ~is_edited=false,
      ~schedule_action=send,
      m^,
    );
  Web.WorkerClient.cancel();
  check(
    bool,
    "returning to the derivation asks again instead of staying stuck",
    true,
    Option.exists(drv_asked(m^), ~f=id => id != first_id),
  );
};

let tests = (
  "ScratchMode.agent",
  [
    test_case(
      "resetting current slide keeps background evaluation",
      `Quick,
      TestStore.with_clean_store(reset_keeps_background_eval),
    ),
    test_case(
      "leaving a derivation after worker finish re-asks on return",
      `Quick,
      TestStore.with_clean_store(leaving_drv_after_worker_finish_reasks),
    ),
    test_case(
      "timeline log replay",
      `Slow,
      TestStore.with_clean_store(replay_timeline),
    ),
    test_case(
      "background stream leaves stored editor alone",
      `Quick,
      TestStore.with_clean_store(background_stream),
    ),
    test_case(
      "worker results leave stored editor alone",
      `Quick,
      TestStore.with_clean_store(worker_saves),
    ),
    test_case(
      "background eval updates leave stored editor alone",
      `Quick,
      TestStore.with_clean_store(background_eval_leaves_stored_editor_alone),
    ),
    test_case("hidden test results", `Quick, hidden_results(~undo=false)),
    test_case(
      "undo a pending hidden edit",
      `Quick,
      hidden_results(~undo=true),
    ),
    test_case("dormant after undo", `Quick, dormant_reply),
    test_case(
      "agent reply follows its slide",
      `Quick,
      agent_reply_follows_its_slide,
    ),
    test_case("slide ids are stable", `Quick, slide_id_is_stable),
    test_case(
      "agent reply to a deleted slide is dropped",
      `Quick,
      agent_reply_to_deleted_slide_is_dropped,
    ),
    test_case(
      "a background slide's reply is saved",
      `Quick,
      background_slide_persists,
    ),
  ],
);
