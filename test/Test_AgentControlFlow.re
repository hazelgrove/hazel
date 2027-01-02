open Poly;
/** Tests for [[Agent.Update]]: Stop / flight sequence ignore, send queue flush,
    and matching [[ApiErrorResponse]] ignore paths — deterministic (no HTTP). */
open Alcotest;
open Haz3lcore;
open Util;
open Web;

let mk_reply =
    (~content: string="", tool_calls: list(OpenRouter.Reply.Model.tool_call))
    : OpenRouter.Reply.Model.t => {
  content,
  tool_calls,
  usage: None,
  reasoning: None,
};

let cell_editor = () =>
  CellEditor.Model.mk(Editor.Model.mk(Zipper.init(), ~root=Exp));

/* Run the phase-2 send deferral synchronously so [drain_scheduled] sees
   DispatchSend; in the browser it is a 0ms timeout (paint gap). */
let () = Agent.Update.defer_dispatch_send := (thunk => thunk());
/* Run the eval-wait re-defer synchronously too, and disable the wait by
   default: these tests use init editors whose evaluation never settles.
   The eval-gate tests below re-enable it locally. */
let () = Agent.Update.defer_eval_wait := ((_, thunk) => thunk());
let () = Agent.Update.max_eval_wait_attempts := 0;

let with_busy_main = (~seq: int, agent: Agent.Model.t): Agent.Model.t => {
  let chat_id = agent.chat_system.current;
  {
    ...agent,
    awaiting_response: Some(chat_id),
    main_llm_seq: seq,
  };
};

let with_chat_queue = (agent: Agent.Model.t, q: list(string)): Agent.Model.t => {
  let chat_id = agent.chat_system.current;
  let chat = ChatSystem.Utils.find_chat(chat_id, agent.chat_system);
  let chat' = {
    ...chat,
    pending_send_queue: q,
  };
  {
    ...agent,
    chat_system: ChatSystem.Utils.update_chat(chat', agent.chat_system),
  };
};

let with_compaction_in_flight =
    (~seq: int, agent: Agent.Model.t): Agent.Model.t => {
  let chat_id = agent.chat_system.current;
  {
    ...agent,
    compaction_in_progress: Some(chat_id),
    compaction_llm_seq: seq,
    awaiting_response: None,
  };
};

let run_update =
    (
      action: Agent.Update.Action.t,
      agent: Agent.Model.t,
      scheduled: ref(list(Agent.Update.Action.t)),
    )
    : Agent.Model.t => {
  let settings = Settings.Model.init;
  let editor = cell_editor();
  let (agent', _) =
    Agent.Update.update(action, agent, editor, settings, x =>
      scheduled := scheduled^ @ [x]
    );
  agent';
};

let run_update_with_editor =
    (
      action: Agent.Update.Action.t,
      agent: Agent.Model.t,
      editor: CellEditor.Model.t,
      scheduled: ref(list(Agent.Update.Action.t)),
    )
    : Agent.Model.t => {
  let settings = Settings.Model.init;
  let (agent', _) =
    Agent.Update.update(action, agent, editor, settings, x =>
      scheduled := scheduled^ @ [x]
    );
  agent';
};

/** Drain [[schedule_action]] callbacks breadth-first until empty or step bound. */
let rec drain_scheduled =
        (
          agent: Agent.Model.t,
          scheduled: ref(list(Agent.Update.Action.t)),
          ~max_rounds: int,
        )
        : Agent.Model.t =>
  if (max_rounds <= 0) {
    Alcotest.fail("drain_scheduled: exceeded max_rounds");
  } else {
    switch (scheduled^) {
    | [] => agent
    | actions =>
      scheduled := [];
      let agent' =
        List.fold_left(
          ~f=(ag, act) => run_update(act, ag, scheduled),
          ~init=agent,
          actions,
        );
      drain_scheduled(agent', scheduled, ~max_rounds=max_rounds - 1);
    };
  };

let linear_contents = (agent: Agent.Model.t, chat_id: Id.t): list(string) => {
  let chat = ChatSystem.Utils.find_chat(chat_id, agent.chat_system);
  Chat.Utils.linearize(chat)
  |> List.map(~f=(m: Message.Model.t) => m.content);
};

let count_substring = (needle: string, haystack: list(string)): int =>
  List.count(haystack, ~f=c => StringUtil.plain_search(needle, c, 0) >= 0);

let index_of_substring =
    (needle: string, haystack: list(string)): option(int) => {
  let rec go = (i: int, xs: list(string)): option(int) =>
    switch (xs) {
    | [] => None
    | [c, ...rest] =>
      if (StringUtil.plain_search(needle, c, 0) >= 0) {
        Some(i);
      } else {
        go(i + 1, rest);
      }
    };
  go(0, haystack);
};

let test_stop_sets_ignore_and_clears_awaiting = () => {
  let agent = with_busy_main(~seq=3, Agent.Utils.init());
  let chat_id = agent.chat_system.current;
  let scheduled = ref([]);
  let agent' =
    run_update(Agent.Update.Action.StopAgenticLoop, agent, scheduled);
  check(
    bool,
    "awaiting cleared",
    true,
    Option.is_none(agent'.awaiting_response),
  );
  check(
    bool,
    "pending_ignore_main matches flight",
    true,
    agent'.pending_ignore_main_reply_seq == Some(3),
  );
  let cs = linear_contents(agent', chat_id);
  check(
    bool,
    "cancel message present",
    true,
    List.exists(
      ~f=c => StringUtil.plain_search("Agent response cancelled", c, 0) >= 0,
      cs,
    ),
  );
};

let is_agent = (m: Message.Model.t): bool =>
  switch (m.role) {
  | Agent(_) => true
  | ToolResult(_)
  | User
  | System(_) => false
  };

let test_handle_llm_response_ignored_for_stopped_flight = () => {
  let agent = with_busy_main(~seq=2, Agent.Utils.init());
  let chat_id = agent.chat_system.current;
  let scheduled = ref([]);
  let after_stop =
    run_update(Agent.Update.Action.StopAgenticLoop, agent, scheduled);
  let n_before =
    List.count(
      Chat.Utils.linearize(
        ChatSystem.Utils.find_chat(chat_id, after_stop.chat_system),
      ),
      ~f=is_agent,
    );
  let late = mk_reply(~content="late_reply_should_not_appear", []);
  let scheduled2 = ref([]);
  let after_late =
    run_update(
      Agent.Update.Action.HandleLLMResponse(late, chat_id, 2, 0),
      after_stop,
      scheduled2,
    );
  check(
    bool,
    "ignore flag cleared after stale reply",
    true,
    Option.is_none(after_late.pending_ignore_main_reply_seq),
  );
  let msgs =
    Chat.Utils.linearize(
      ChatSystem.Utils.find_chat(chat_id, after_late.chat_system),
    );
  let n_after = List.count(msgs, ~f=is_agent);
  check(
    bool,
    "no new agent message from ignored flight",
    true,
    n_after == n_before,
  );
  check(
    bool,
    "late content not in transcript",
    true,
    !
      List.exists(
        ~f=
          c =>
            StringUtil.plain_search("late_reply_should_not_appear", c, 0) >= 0,
        List.map(~f=(m: Message.Model.t) => m.content, msgs),
      ),
  );
};

let test_api_error_main_ignored_for_stopped_flight = () => {
  let agent = with_busy_main(~seq=4, Agent.Utils.init());
  let chat_id = agent.chat_system.current;
  let scheduled = ref([]);
  let after_stop =
    run_update(Agent.Update.Action.StopAgenticLoop, agent, scheduled);
  let err = Message.Utils.mk_api_failure_message("should not append");
  let scheduled2 = ref([]);
  let after_err =
    run_update(
      Agent.Update.Action.ApiErrorResponse(
        chat_id,
        err,
        Agent.MainRequest(4),
      ),
      after_stop,
      scheduled2,
    );
  check(
    bool,
    "ignore cleared",
    true,
    Option.is_none(after_err.pending_ignore_main_reply_seq),
  );
  let cs = linear_contents(after_err, chat_id);
  check(
    bool,
    "ignored API error content absent",
    true,
    !
      List.exists(
        ~f=c => StringUtil.plain_search("should not append", c, 0) >= 0,
        cs,
      ),
  );
};

let test_stop_then_flush_queue_sends_user_after_cancel = () => {
  let agent =
    with_chat_queue(
      with_busy_main(~seq=1, Agent.Utils.init()),
      ["queued_after_stop"],
    );
  let chat_id = agent.chat_system.current;
  let scheduled = ref([]);
  let after_stop =
    run_update(Agent.Update.Action.StopAgenticLoop, agent, scheduled);
  check(
    bool,
    "FlushPendingSend scheduled",
    true,
    List.mem(
      scheduled^,
      Agent.Update.Action.FlushPendingSend(chat_id),
      ~equal=Poly.equal,
    ),
  );
  let after_drain = drain_scheduled(after_stop, scheduled, ~max_rounds=8);
  let chat = ChatSystem.Utils.find_chat(chat_id, after_drain.chat_system);
  check(bool, "queue drained", true, chat.pending_send_queue == []);
  let cs = linear_contents(after_drain, chat_id);
  let i_cancel =
    index_of_substring("Agent response cancelled", cs)
    |> Option.value(~default=-1);
  let i_queued = index_of_substring("queued_after_stop", cs);
  check(bool, "cancel before queued user", true, i_cancel >= 0);
  switch (i_queued) {
  | None => Alcotest.fail("expected queued user message")
  | Some(iq) => check(bool, "ordering", true, i_cancel < iq)
  };
};

let test_send_while_busy_enqueues = () => {
  let agent = with_busy_main(~seq=1, Agent.Utils.init());
  let chat_id = agent.chat_system.current;
  let scheduled = ref([]);
  let after_send =
    run_update(
      Agent.Update.Action.SendMessage(
        Message.Utils.mk_user_message("queued_while_busy_token"),
        chat_id,
      ),
      agent,
      scheduled,
    );
  let chat = ChatSystem.Utils.find_chat(chat_id, after_send.chat_system);
  check(
    bool,
    "message queued not inline-appended as sole path",
    true,
    chat.pending_send_queue == ["queued_while_busy_token"],
  );
  check(bool, "no dispatch deferred while busy", true, scheduled^ == []);
  check(
    int,
    "queued message not appended to transcript",
    0,
    count_substring(
      "queued_while_busy_token",
      linear_contents(after_send, chat_id),
    ),
  );
};

/* Phase 1 of SendMessage appends the user message immediately (optimistic
   feedback); all dispatch work is deferred to DispatchSend. */
let test_send_appends_user_message_before_dispatch = () => {
  let agent = Agent.Utils.init();
  let chat_id = agent.chat_system.current;
  let scheduled = ref([]);
  let after_phase1 =
    run_update(
      Agent.Update.Action.SendMessage(
        Message.Utils.mk_user_message("optimistic_hello"),
        chat_id,
      ),
      agent,
      scheduled,
    );
  let cs = linear_contents(after_phase1, chat_id);
  check(
    int,
    "user message visible before deferred dispatch",
    1,
    count_substring("optimistic_hello", cs),
  );
  check(
    int,
    "dispatch has not run yet (no api-key failure)",
    0,
    count_substring("API key is required", cs),
  );
  check(
    bool,
    "dispatch pending for this chat",
    true,
    after_phase1.pending_dispatch_send == Some(chat_id),
  );
  check(
    bool,
    "DispatchSend deferred",
    true,
    List.mem(
      scheduled^,
      Agent.Update.Action.DispatchSend(chat_id, after_phase1.main_llm_seq),
      ~equal=Poly.equal,
    ),
  );
  check(
    bool,
    "not yet awaiting a response",
    true,
    Option.is_none(after_phase1.awaiting_response),
  );
};

let test_send_dispatches_exactly_once_after_drain = () => {
  let agent = Agent.Utils.init();
  let chat_id = agent.chat_system.current;
  let scheduled = ref([]);
  let after_phase1 =
    run_update(
      Agent.Update.Action.SendMessage(
        Message.Utils.mk_user_message("dispatch_once"),
        chat_id,
      ),
      agent,
      scheduled,
    );
  let after = drain_scheduled(after_phase1, scheduled, ~max_rounds=8);
  let cs = linear_contents(after, chat_id);
  /* Settings.Model.init has no API key, so each dispatch appends exactly
     one api-key failure: a single occurrence pins a single dispatch. */
  check(
    int,
    "dispatched exactly once",
    1,
    count_substring("API key is required", cs),
  );
  check(
    int,
    "user message appended once",
    1,
    count_substring("dispatch_once", cs),
  );
  check(
    bool,
    "dispatch flag cleared",
    true,
    Option.is_none(after.pending_dispatch_send),
  );
};

let check_stop_cancels_dispatch = (agent: Agent.Model.t, action) => {
  let chat_id = agent.chat_system.current;
  let scheduled = ref([]);
  let pending = run_update(action, agent, scheduled);
  check(
    bool,
    "another send is pending",
    true,
    pending.pending_dispatch_send == Some(chat_id),
  );
  let after_stop =
    run_update(Agent.Update.Action.StopAgenticLoop, pending, scheduled);
  check(
    bool,
    "pending dispatch cleared by Stop",
    true,
    Option.is_none(after_stop.pending_dispatch_send),
  );
  let after = drain_scheduled(after_stop, scheduled, ~max_rounds=8);
  let cs = linear_contents(after, chat_id);
  check(
    int,
    "stale DispatchSend did not fire",
    0,
    count_substring("API key is required", cs),
  );
  check(
    bool,
    "cancel line present",
    true,
    List.exists(
      ~f=c => StringUtil.plain_search("Agent response cancelled", c, 0) >= 0,
      cs,
    ),
  );
  check(
    bool,
    "not awaiting after stopped gap",
    true,
    Option.is_none(after.awaiting_response),
  );
};

let test_stop_during_dispatch_gap_cancels_send = () => {
  let agent = Agent.Utils.init();
  check_stop_cancels_dispatch(
    agent,
    SendMessage(
      Message.Utils.mk_user_message("gap_message"),
      agent.chat_system.current,
    ),
  );
};

let test_stop_after_tool_round = () => {
  let agent = with_busy_main(~seq=1, Agent.Utils.init());
  let reply =
    mk_reply([
      {
        id: "call-1",
        name: "unset_active_task",
        args: `Assoc([]),
      },
    ]);
  check_stop_cancels_dispatch(
    agent,
    HandleLLMResponse(
      reply,
      agent.chat_system.current,
      agent.main_llm_seq,
      0,
    ),
  );
};

let test_handle_compaction_reply_ignored_after_stop = () => {
  let agent = with_compaction_in_flight(~seq=2, Agent.Utils.init());
  let chat_id = agent.chat_system.current;
  let scheduled = ref([]);
  let after_stop =
    run_update(Agent.Update.Action.StopAgenticLoop, agent, scheduled);
  check(
    bool,
    "compaction cleared",
    true,
    Option.is_none(after_stop.compaction_in_progress),
  );
  check(
    option(int),
    "pending_ignore_compaction",
    Some(2),
    after_stop.pending_ignore_compaction_reply_seq,
  );
  let summary = mk_reply(~content="phantom summary", []);
  let scheduled2 = ref([]);
  let after =
    run_update(
      Agent.Update.Action.HandleCompactionLLMReply(summary, chat_id, 2),
      after_stop,
      scheduled2,
    );
  check(
    bool,
    "ignore compaction cleared",
    true,
    Option.is_none(after.pending_ignore_compaction_reply_seq),
  );
  let cs = linear_contents(after, chat_id);
  check(
    bool,
    "no compaction summary content",
    true,
    !
      List.exists(
        ~f=c => StringUtil.plain_search("phantom summary", c, 0) >= 0,
        cs,
      ),
  );
};

let test_tool_allowed_in_mode_edit_allows_all = () => {
  check(
    bool,
    "Edit allows edit tool",
    true,
    Agent.Update.tool_allowed_in_mode(Edit, "update_definition"),
  );
  check(
    bool,
    "Edit allows workbench tool",
    true,
    Agent.Update.tool_allowed_in_mode(Edit, "create_new_task"),
  );
  check(
    bool,
    "Edit allows overlay tool",
    true,
    Agent.Update.tool_allowed_in_mode(Edit, "place_probe"),
  );
};

let test_tool_allowed_in_mode_plan_blocks_edit_only = () => {
  check(
    bool,
    "Plan blocks edit tool",
    false,
    Agent.Update.tool_allowed_in_mode(Plan, "update_definition"),
  );
  check(
    bool,
    "Plan allows workbench tool",
    true,
    Agent.Update.tool_allowed_in_mode(Plan, "create_new_task"),
  );
  check(
    bool,
    "Plan allows overlay tool",
    true,
    Agent.Update.tool_allowed_in_mode(Plan, "place_probe"),
  );
};

let test_tool_allowed_in_mode_converse_blocks_edit_workbench_overlay = () => {
  check(
    bool,
    "Converse blocks edit tool",
    false,
    Agent.Update.tool_allowed_in_mode(Converse, "update_definition"),
  );
  check(
    bool,
    "Converse blocks workbench tool",
    false,
    Agent.Update.tool_allowed_in_mode(Converse, "create_new_task"),
  );
  check(
    bool,
    "Converse blocks overlay tool",
    false,
    Agent.Update.tool_allowed_in_mode(Converse, "place_probe"),
  );
  check(
    bool,
    "Converse allows unknown/view tool",
    true,
    Agent.Update.tool_allowed_in_mode(Converse, "expand_binding"),
  );
};

let test_backoff_ms_exponential_formula = () => {
  check(
    float(0.0),
    "attempt 0 = 1000ms",
    1000.0,
    Agent.Update.backoff_ms(0),
  );
  check(
    float(0.0),
    "attempt 1 = 2000ms",
    2000.0,
    Agent.Update.backoff_ms(1),
  );
  check(
    float(0.0),
    "attempt 2 = 4000ms",
    4000.0,
    Agent.Update.backoff_ms(2),
  );
  check(
    float(0.0),
    "attempt 3 = 8000ms",
    8000.0,
    Agent.Update.backoff_ms(3),
  );
};

let test_stream_delta_dropped_when_flight_ignored = () => {
  let agent = Agent.Utils.init();
  let chat_id = agent.chat_system.current;
  let agent = {
    ...agent,
    main_llm_seq: 5,
    pending_ignore_main_reply_seq: Some(5),
    pending_assistant_content: "",
  };
  let scheduled = ref([]);
  let after =
    run_update(
      Agent.Update.Action.StreamDelta(
        chat_id,
        5,
        "should_not_land",
        "also_should_not_land",
      ),
      agent,
      scheduled,
    );
  check(
    string,
    "content unchanged when seq matches pending_ignore",
    "",
    after.pending_assistant_content,
  );
  check(
    string,
    "reasoning unchanged when seq matches pending_ignore",
    "",
    after.pending_assistant_reasoning,
  );
};

let test_stream_delta_accumulates_when_not_ignored = () => {
  let agent = Agent.Utils.init();
  let chat_id = agent.chat_system.current;
  let agent = {
    ...agent,
    awaiting_response: Some(chat_id),
    main_llm_seq: 7,
    pending_ignore_main_reply_seq: None,
    pending_assistant_content: "pre_",
    pending_assistant_reasoning: "r_",
  };
  let scheduled = ref([]);
  let after =
    run_update(
      Agent.Update.Action.StreamDelta(chat_id, 7, "post", "eason"),
      agent,
      scheduled,
    );
  check(
    string,
    "content appended",
    "pre_post",
    after.pending_assistant_content,
  );
  check(
    string,
    "reasoning appended",
    "r_eason",
    after.pending_assistant_reasoning,
  );
};

let test_stream_delta_accumulates_on_seq_mismatch = () => {
  /* pending_ignore is set for a *different* flight_seq; current delta
     belongs to a fresh flight and should accumulate. */
  let agent = Agent.Utils.init();
  let chat_id = agent.chat_system.current;
  let agent = {
    ...agent,
    awaiting_response: Some(chat_id),
    main_llm_seq: 9,
    pending_ignore_main_reply_seq: Some(8),
    pending_assistant_content: "",
  };
  let scheduled = ref([]);
  let after =
    run_update(
      Agent.Update.Action.StreamDelta(chat_id, 9, "live", ""),
      agent,
      scheduled,
    );
  check(
    string,
    "live delta accumulates despite stale ignore flag",
    "live",
    after.pending_assistant_content,
  );
};

/* --- Eval-settled dispatch gate ---------------------------------------- */

let with_pending_dispatch = (agent: Agent.Model.t) =>
  AgentSend.defer_follow_up_llm(agent, agent.chat_system.current, _ => ());

/* A dispatch arriving while evaluation is pending re-defers and keeps the
   pending flag, so probe values/test results are present at send time. */
let test_eval_gate_waits_while_pending = () => {
  Agent.Update.max_eval_wait_attempts := 3;
  let agent = with_pending_dispatch(Agent.Utils.init());
  let chat_id = agent.chat_system.current;
  let scheduled = ref([]);
  /* init editor's result is ResultPending(AwaitingWorkerAck) */
  let agent' =
    run_update(
      Agent.Update.Action.DispatchSend(chat_id, agent.main_llm_seq),
      agent,
      scheduled,
    );
  Agent.Update.max_eval_wait_attempts := 0;
  check(
    bool,
    "pending flag survives the wait",
    true,
    agent'.pending_dispatch_send == Some(chat_id),
  );
  check(
    bool,
    "a retry DispatchSend was scheduled",
    true,
    List.exists(
      ~f=
        fun
        | Agent.Update.Action.DispatchSend(id, seq) =>
          Id.equal(id, chat_id) && seq == agent.main_llm_seq
        | _ => false,
      scheduled^,
    ),
  );
};

/* Attempt budget exhausted: dispatch proceeds anyway (timeout escape). */
let test_eval_gate_gives_up_after_budget = () => {
  /* budget 0 = give up immediately even though eval is pending */
  let agent = with_pending_dispatch(Agent.Utils.init());
  let chat_id = agent.chat_system.current;
  let scheduled = ref([]);
  let agent' =
    run_update(
      Agent.Update.Action.DispatchSend(chat_id, agent.main_llm_seq),
      agent,
      scheduled,
    );
  check(
    bool,
    "pending flag consumed",
    true,
    agent'.pending_dispatch_send == None,
  );
};

/* Settled evaluation: no wait, flag consumed on the first dispatch. */
let test_eval_gate_settled_dispatches = () => {
  /* The gate also waits for debounced statics, which an earlier test may have
     left pending: its timer can't fire while the suite runs. */
  CodeWithStatics.StaticsDebounce.timer_id := None;
  CodeWithStatics.StaticsDebounce.force_on_next := false;
  Agent.Update.max_eval_wait_attempts := 3;
  let agent = with_pending_dispatch(Agent.Utils.init());
  let chat_id = agent.chat_system.current;
  let ce = cell_editor();
  let ce = {
    ...ce,
    result: {
      ...ce.result,
      result: Calc.NewValue(Language.ProgramResult.ResultFail(Timeout)),
    },
  };
  let scheduled = ref([]);
  let agent' =
    run_update_with_editor(
      Agent.Update.Action.DispatchSend(chat_id, agent.main_llm_seq),
      agent,
      ce,
      scheduled,
    );
  Agent.Update.max_eval_wait_attempts := 0;
  check(
    bool,
    "pending flag consumed without retry",
    true,
    agent'.pending_dispatch_send == None
    && !
         List.exists(
           ~f=
             fun
             | Agent.Update.Action.DispatchSend(_) => true
             | _ => false,
           scheduled^,
         ),
  );
};

/* Answers arrive on whichever slide is current, or after their chat was
   deleted. */
let test_answers_for_a_missing_chat_are_dropped = () => {
  let agent = Agent.Utils.init();
  let gone = Id.mk();
  let reply = mk_reply(~content="late", []);
  let err = Message.Utils.mk_api_failure_message("late");
  let late: list(Agent.Update.Action.t) = [
    HandleChatNamingResponse("T", gone, 1),
    ChatSystemAction(SwitchChat(gone)),
    ChatSystemAction(DeleteChat(gone)),
    HandleLLMResponse(reply, gone, 1, 0),
    HandleCompactionLLMReply(reply, gone, 1),
    ApiErrorResponse(gone, err, MainRequest(1)),
    StreamDelta(gone, 1, "late", ""),
    AppendSlashCommandOutput(gone, Notice("late")),
    RetryApiError(gone, 0, 1),
    DoRetryApiSend(gone, 0, 1),
    RetryEmptyResponse(gone, 0, 1),
    DispatchSend(gone, 1),
    FlushPendingSend(gone),
  ];
  List.iter(
    ~f=
      (action: Agent.Update.Action.t) => {
        let scheduled = ref([]);
        let after = run_update(action, agent, scheduled);
        let name = Agent.Update.Action.show(action);
        check(
          bool,
          name ++ " leaves the chats alone",
          true,
          phys_equal(after.chat_system, agent.chat_system),
        );
        check(
          string,
          name ++ " streams nothing",
          "",
          after.pending_assistant_content,
        );
        check(int, name ++ " schedules nothing", 0, List.length(scheduled^));
      },
    late,
  );
};

let test_deleting_a_chat_releases_its_work = () => {
  let check_deleted = (~last, agent: Agent.Model.t) => {
    let id = agent.chat_system.current;
    let scheduled = ref([]);
    let run = (agent, action) => run_update(action, agent, scheduled);
    let before =
      last
        ? agent : run(agent, ChatSystemAction(NewChat("system", "notes")));
    let deleted = run(before, ChatSystemAction(DeleteChat(id)));
    check(
      bool,
      "no outstanding response",
      true,
      Option.is_none(deleted.awaiting_response),
    );
    check(
      bool,
      "no deferred send",
      true,
      Option.is_none(deleted.pending_dispatch_send),
    );
    check(
      bool,
      "no compaction",
      true,
      Option.is_none(deleted.compaction_in_progress),
    );
    let stopped = run(deleted, StopAgenticLoop);
    let late =
      run(
        stopped,
        HandleLLMResponse(mk_reply(~content="late", []), id, 1, 0),
      );
    check(
      bool,
      "chats untouched",
      true,
      phys_equal(late.chat_system, deleted.chat_system),
    );
    check(int, "no scheduled work", 0, List.length(scheduled^));
  };
  List.iter(
    [
      with_busy_main(~seq=1),
      with_pending_dispatch,
      with_compaction_in_flight(~seq=1),
    ],
    ~f=start => {
      let busy = start(Agent.Utils.init());
      check_deleted(~last=false, busy);
      check_deleted(~last=true, busy);
    },
  );
};

let test_releasing_a_chat_drops_its_stream = () => {
  let streaming = (agent: Agent.Model.t) => {
    ...with_busy_main(~seq=1, agent),
    pending_assistant_content: "partial",
    pending_assistant_reasoning: "thought",
  };
  let agent = streaming(Agent.Utils.init());
  let deleted = agent.chat_system.current;
  let scheduled = ref([]);
  let without =
    run_update(
      ChatSystemAction(DeleteChat(deleted)),
      run_update(
        ChatSystemAction(NewChat("system", "notes")),
        agent,
        scheduled,
      ),
      scheduled,
    );
  let released =
    run_update(StreamDelta(deleted, 1, "more", ""), without, scheduled);
  check(string, "content dropped", "", released.pending_assistant_content);
  check(
    string,
    "reasoning dropped",
    "",
    released.pending_assistant_reasoning,
  );
  /* another chat's answer leaves the stream alone */
  let other =
    run_update(StreamDelta(Id.mk(), 1, "late", ""), agent, scheduled);
  check(string, "content kept", "partial", other.pending_assistant_content);
  check(
    string,
    "reasoning kept",
    "thought",
    other.pending_assistant_reasoning,
  );
};

/* Exercise the two real response handlers without making network requests.
   Complete the model turn before delivering the name to the same chat. */
let test_naming_dispatch = () => {
  module Js = Js_of_ocaml.Js;
  let xhr =
    Js.Unsafe.eval_string(
      {|(class FakeRequest {
    open() {}
    setRequestHeader() {}
    send(body) {
      if (JSON.parse(body).stream) FakeRequest.main = this;
      else FakeRequest.nameRequest = this;
    }
    reply(text) {
      this.status = 200;
      this.responseText = text;
      this.readyState = 4;
      this.onreadystatechange();
    }
    static finish() {
      FakeRequest.main.reply('data: {"choices":[{"delta":{"content":"Done"}}]}\n\n');
      FakeRequest.nameRequest.reply('{"choices":[{"message":{"content":"Addition"}}]}');
    }
  })|},
    );
  let agent = Agent.Utils.init();
  let id = agent.chat_system.current;
  let queued = ref([]);
  let pending =
    run_update(
      SendMessage(Message.Utils.mk_user_message("Add two numbers"), id),
      agent,
      queued,
    );
  let dispatch = List.hd_exn(queued^);
  queued := [];
  let settings = Settings.Model.init;
  let settings = {
    ...settings,
    agent_globals: {
      ...settings.agent_globals,
      api_key: Some("test"),
      active_llm:
        Some({
          id: "test",
          name: "test",
          pricing: {
            prompt: "0",
            completion: "0",
          },
          context_length: None,
          supports_reasoning: false,
        }),
    },
  };
  let waiting =
    FakePage.with_props(
      FakePage.window,
      [("XMLHttpRequest", Js.Unsafe.inject(xhr))],
      () => {
        let (waiting, _) =
          Agent.Update.update(dispatch, pending, cell_editor(), settings, a =>
            queued := queued^ @ [a]
          );
        let _: unit = Js.Unsafe.meth_call(xhr, "finish", [||]);
        waiting;
      },
    );
  check(
    bool,
    "title belongs to the scheduled send",
    true,
    List.mem(
      queued^,
      Agent.Update.Action.HandleChatNamingResponse(
        "Addition",
        id,
        pending.main_llm_seq,
      ),
      ~equal=Poly.equal,
    ),
  );
  let named = drain_scheduled(waiting, queued, ~max_rounds=4);
  check(
    bool,
    "model reply finished",
    true,
    Option.is_none(named.awaiting_response),
  );
  check(
    string,
    "title accepted",
    "Addition",
    ChatSystem.Utils.find_chat(id, named.chat_system).title,
  );
};

let tests = [
  (
    "AgentControlFlow",
    [
      test_case(
        "tool_allowed_in_mode: Edit allows edit/workbench/overlay tools",
        `Quick,
        test_tool_allowed_in_mode_edit_allows_all,
      ),
      test_case(
        "tool_allowed_in_mode: Plan blocks edit, allows workbench/overlay",
        `Quick,
        test_tool_allowed_in_mode_plan_blocks_edit_only,
      ),
      test_case(
        "tool_allowed_in_mode: Converse blocks edit/workbench/overlay",
        `Quick,
        test_tool_allowed_in_mode_converse_blocks_edit_workbench_overlay,
      ),
      test_case(
        "backoff_ms: exponential 1000 * 2^n for attempts 0..3",
        `Quick,
        test_backoff_ms_exponential_formula,
      ),
      test_case(
        "StreamDelta: dropped when flight_seq matches pending_ignore_main",
        `Quick,
        test_stream_delta_dropped_when_flight_ignored,
      ),
      test_case(
        "StreamDelta: accumulates content+reasoning when not ignored",
        `Quick,
        test_stream_delta_accumulates_when_not_ignored,
      ),
      test_case(
        "StreamDelta: accumulates when pending_ignore is for a different seq",
        `Quick,
        test_stream_delta_accumulates_on_seq_mismatch,
      ),
      test_case(
        "releasing a deleted chat drops its streamed text",
        `Quick,
        test_releasing_a_chat_drops_its_stream,
      ),
      test_case(
        "StopAgenticLoop: clears awaiting, sets pending_ignore_main for current flight",
        `Quick,
        test_stop_sets_ignore_and_clears_awaiting,
      ),
      test_case(
        "HandleLLMResponse: matching flight after Stop is ignored (no agent text)",
        `Quick,
        test_handle_llm_response_ignored_for_stopped_flight,
      ),
      test_case(
        "ApiErrorResponse MainRequest: matching flight after Stop does not append error",
        `Quick,
        test_api_error_main_ignored_for_stopped_flight,
      ),
      test_case(
        "Send while busy enqueues into pending_send_queue",
        `Quick,
        test_send_while_busy_enqueues,
      ),
      test_case(
        "the dispatched chat name arrives after the main reply",
        `Quick,
        test_naming_dispatch,
      ),
      test_case(
        "SendMessage phase 1: user message appended before deferred dispatch",
        `Quick,
        test_send_appends_user_message_before_dispatch,
      ),
      test_case(
        "SendMessage: draining deferred DispatchSend dispatches exactly once",
        `Quick,
        test_send_dispatches_exactly_once_after_drain,
      ),
      test_case(
        "Stop after a tool round cancels its deferred follow-up",
        `Quick,
        test_stop_after_tool_round,
      ),
      test_case(
        "Stop in phase-1/phase-2 gap cancels the pending dispatch",
        `Quick,
        test_stop_during_dispatch_gap_cancels_send,
      ),
      test_case(
        "Stop then flush: cancel line before queued user send",
        `Quick,
        test_stop_then_flush_queue_sends_user_after_cancel,
      ),
      test_case(
        "HandleCompactionLLMReply: ignored after compaction Stop",
        `Quick,
        test_handle_compaction_reply_ignored_after_stop,
      ),
      test_case(
        "eval gate: pending evaluation defers the dispatch",
        `Quick,
        test_eval_gate_waits_while_pending,
      ),
      test_case(
        "eval gate: exhausted budget dispatches anyway",
        `Quick,
        test_eval_gate_gives_up_after_budget,
      ),
      test_case(
        "eval gate: settled evaluation dispatches immediately",
        `Quick,
        test_eval_gate_settled_dispatches,
      ),
      test_case(
        "late answers for a missing chat are dropped",
        `Quick,
        test_answers_for_a_missing_chat_are_dropped,
      ),
      test_case(
        "deleting a busy chat releases its work before Stop or delivery",
        `Quick,
        test_deleting_a_chat_releases_its_work,
      ),
    ],
  ),
];
