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

let test_stop_during_dispatch_gap_cancels_send = () => {
  let agent = Agent.Utils.init();
  let chat_id = agent.chat_system.current;
  let scheduled = ref([]);
  let after_phase1 =
    run_update(
      Agent.Update.Action.SendMessage(
        Message.Utils.mk_user_message("gap_message"),
        chat_id,
      ),
      agent,
      scheduled,
    );
  let after_stop =
    run_update(Agent.Update.Action.StopAgenticLoop, after_phase1, scheduled);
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

/* A stale DispatchSend from a stopped turn must not consume a replacement
   send that is waiting on its own DispatchSend in the same chat. */
let test_stale_dispatch_does_not_consume_replacement_send = () => {
  let agent = Agent.Utils.init();
  let chat_id = agent.chat_system.current;
  let sched1 = ref([]);
  let after_first =
    run_update(
      Agent.Update.Action.SendMessage(
        Message.Utils.mk_user_message("first_message"),
        chat_id,
      ),
      agent,
      sched1,
    );
  let first_dispatch =
    switch (sched1^) {
    | [Agent.Update.Action.DispatchSend(_, _) as a] => a
    | actions =>
      Alcotest.fail(
        Printf.sprintf(
          "expected one DispatchSend for first send, got %d",
          List.length(actions),
        ),
      )
    };
  let after_stop =
    run_update(Agent.Update.Action.StopAgenticLoop, after_first, ref([]));
  let sched2 = ref([]);
  let after_second =
    run_update(
      Agent.Update.Action.SendMessage(
        Message.Utils.mk_user_message("second_message"),
        chat_id,
      ),
      after_stop,
      sched2,
    );
  let second_dispatch =
    switch (sched2^) {
    | [Agent.Update.Action.DispatchSend(_, _) as a] => a
    | actions =>
      Alcotest.fail(
        Printf.sprintf(
          "expected one DispatchSend for second send, got %d",
          List.length(actions),
        ),
      )
    };
  check(
    bool,
    "second send has distinct flight sequence",
    false,
    Poly.equal(first_dispatch, second_dispatch),
  );
  let after_stale = run_update(first_dispatch, after_second, ref([]));
  check(
    bool,
    "second send stays pending after stale first dispatch",
    true,
    Option.equal(Id.equal, Some(chat_id), after_stale.pending_dispatch_send),
  );
  check(
    int,
    "stale first dispatch does not fire second send early",
    0,
    count_substring(
      "API key is required",
      linear_contents(after_stale, chat_id),
    ),
  );
  let after_own = run_update(second_dispatch, after_stale, ref([]));
  check(
    bool,
    "second send consumes pending flag on its own dispatch",
    true,
    Option.is_none(after_own.pending_dispatch_send),
  );
  check(
    int,
    "second send dispatches once on its own callback",
    1,
    count_substring(
      "API key is required",
      linear_contents(after_own, chat_id),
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

let with_pending_dispatch = (agent: Agent.Model.t): Agent.Model.t => {
  ...agent,
  pending_dispatch_send: Some(agent.chat_system.current),
};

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
    List.mem(
      scheduled^,
      Agent.Update.Action.DispatchSend(chat_id, agent.main_llm_seq),
      ~equal=Poly.equal,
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

/* -- Deleting a chat with work in flight -------------------------------- */

/** Start a second chat and delete the first one. The second chat is now
    current. */
let delete_first_chat =
    (
      agent: Agent.Model.t,
      scheduled: ref(list(Agent.Update.Action.t)),
      ~busy_chat_id: Id.t,
    )
    : Agent.Model.t => {
  let agent =
    run_update(
      Agent.Update.Action.ChatSystemAction(
        ChatSystem.Update.Action.NewChat(
          agent.prompting.system_prompt,
          agent.prompting.dev_notes,
        ),
      ),
      agent,
      scheduled,
    );
  run_update(
    Agent.Update.Action.ChatSystemAction(
      ChatSystem.Update.Action.DeleteChat(busy_chat_id),
    ),
    agent,
    scheduled,
  );
};

let check_chat_gone = (agent: Agent.Model.t, chat_id: Id.t) =>
  check(
    bool,
    "deleted chat stays deleted",
    true,
    Option.is_none(Id.Map.find(agent.chat_system.chat_map, chat_id)),
  );

let check_not_busy = (agent: Agent.Model.t) => {
  check(
    bool,
    "not awaiting a response",
    true,
    Option.is_none(agent.awaiting_response),
  );
  check(
    bool,
    "no compaction in progress",
    true,
    Option.is_none(agent.compaction_in_progress),
  );
  check(
    bool,
    "no pending dispatch",
    true,
    Option.is_none(agent.pending_dispatch_send),
  );
};

let test_delete_chat_cancels_main_request = () => {
  let agent = with_busy_main(~seq=3, Agent.Utils.init());
  let deleted = agent.chat_system.current;
  let scheduled = ref([]);
  let after = delete_first_chat(agent, scheduled, ~busy_chat_id=deleted);
  check_not_busy(after);
  check(
    bool,
    "late reply for the deleted chat's flight is ignored",
    true,
    after.pending_ignore_main_reply_seq == Some(3),
  );
  check(
    int,
    "no cancel line in the remaining chat",
    0,
    count_substring(
      "cancelled",
      linear_contents(after, after.chat_system.current),
    ),
  );
};

let test_late_tool_call_reply_for_deleted_chat = () => {
  let agent = with_busy_main(~seq=1, Agent.Utils.init());
  let deleted = agent.chat_system.current;
  let scheduled = ref([]);
  let after_delete =
    delete_first_chat(agent, scheduled, ~busy_chat_id=deleted);
  let tool_call: OpenRouter.Reply.Model.tool_call = {
    id: "tc1",
    name: "go_to",
    args: `Assoc([]),
  };
  let after =
    run_update(
      Agent.Update.Action.HandleLLMResponse(
        mk_reply([tool_call]),
        deleted,
        1,
        0,
      ),
      after_delete,
      scheduled,
    );
  let after = drain_scheduled(after, scheduled, ~max_rounds=8);
  check_chat_gone(after, deleted);
  check_not_busy(after);
};

let test_late_api_error_for_deleted_chat = () => {
  let agent = with_busy_main(~seq=2, Agent.Utils.init());
  let deleted = agent.chat_system.current;
  let scheduled = ref([]);
  let after_delete =
    delete_first_chat(agent, scheduled, ~busy_chat_id=deleted);
  let remaining = after_delete.chat_system.current;
  let after =
    run_update(
      Agent.Update.Action.ApiErrorResponse(
        deleted,
        Message.Utils.mk_api_failure_message("late_error_for_deleted_chat"),
        Agent.MainRequest(2),
      ),
      after_delete,
      scheduled,
    );
  let after = drain_scheduled(after, scheduled, ~max_rounds=8);
  check_chat_gone(after, deleted);
  check_not_busy(after);
  check(
    int,
    "late error not appended to the remaining chat",
    0,
    count_substring(
      "late_error_for_deleted_chat",
      linear_contents(after, remaining),
    ),
  );
};

let test_retry_after_backoff_for_deleted_chat = () => {
  let agent = with_busy_main(~seq=1, Agent.Utils.init());
  let deleted = agent.chat_system.current;
  let scheduled = ref([]);
  let after_delete =
    delete_first_chat(agent, scheduled, ~busy_chat_id=deleted);
  let after =
    run_update(
      Agent.Update.Action.DoRetryApiSend(deleted, 0, 1),
      after_delete,
      scheduled,
    );
  check_chat_gone(after, deleted);
  check_not_busy(after);
  check(
    bool,
    "retry consumed the ignore flag",
    true,
    Option.is_none(after.pending_ignore_main_reply_seq),
  );
};

let test_stale_retry = () => {
  let agent = with_busy_main(~seq=1, Agent.Utils.init());
  let deleted = agent.chat_system.current;
  let scheduled = ref([]);
  let remaining = delete_first_chat(agent, scheduled, ~busy_chat_id=deleted);
  let busy = with_busy_main(~seq=2, remaining);
  let after =
    run_update(
      Agent.Update.Action.DoRetryApiSend(deleted, 0, 1),
      busy,
      scheduled,
    );
  check(
    bool,
    "new request still owns the stream",
    true,
    phys_equal(after, busy),
  );
};

let test_late_compaction_reply_for_deleted_chat = () => {
  let agent = with_compaction_in_flight(~seq=2, Agent.Utils.init());
  let deleted = agent.chat_system.current;
  let scheduled = ref([]);
  let after_delete =
    delete_first_chat(agent, scheduled, ~busy_chat_id=deleted);
  check(
    bool,
    "late compaction reply for the deleted chat is ignored",
    true,
    after_delete.pending_ignore_compaction_reply_seq == Some(2),
  );
  let after =
    run_update(
      Agent.Update.Action.HandleCompactionLLMReply(
        mk_reply(~content="summary_for_deleted_chat", []),
        deleted,
        2,
      ),
      after_delete,
      scheduled,
    );
  check_chat_gone(after, deleted);
  check_not_busy(after);
  check(
    bool,
    "compaction ignore flag consumed",
    true,
    Option.is_none(after.pending_ignore_compaction_reply_seq),
  );
};

let test_superseded_compaction = () => {
  let agent = with_compaction_in_flight(~seq=2, Agent.Utils.init());
  let deleted = agent.chat_system.current;
  let scheduled = ref([]);
  let remaining = delete_first_chat(agent, scheduled, ~busy_chat_id=deleted);
  let newer = with_compaction_in_flight(~seq=3, remaining);
  let stopped = run_update(StopAgenticLoop, newer, scheduled);
  let busy = with_compaction_in_flight(~seq=4, stopped);
  let after =
    run_update(
      HandleCompactionLLMReply(mk_reply(~content="old", []), deleted, 2),
      busy,
      scheduled,
    );
  check(bool, "new compaction untouched", true, phys_equal(busy, after));
};

let test_delete_chat_in_dispatch_gap = () => {
  let agent = Agent.Utils.init();
  let deleted = agent.chat_system.current;
  let scheduled = ref([]);
  let after_phase1 =
    run_update(
      Agent.Update.Action.SendMessage(
        Message.Utils.mk_user_message("gap_message"),
        deleted,
      ),
      agent,
      ref([]),
    );
  let after_delete =
    delete_first_chat(after_phase1, scheduled, ~busy_chat_id=deleted);
  let after =
    run_update(
      Agent.Update.Action.DispatchSend(deleted, after_phase1.main_llm_seq),
      after_delete,
      scheduled,
    );
  let after = drain_scheduled(after, scheduled, ~max_rounds=8);
  check_chat_gone(after, deleted);
  check_not_busy(after);
};

let test_send_in_remaining_chat_after_delete = () => {
  let agent = with_busy_main(~seq=1, Agent.Utils.init());
  let deleted = agent.chat_system.current;
  let scheduled = ref([]);
  let after_delete =
    delete_first_chat(agent, scheduled, ~busy_chat_id=deleted);
  let remaining = after_delete.chat_system.current;
  let after =
    run_update(
      Agent.Update.Action.SendMessage(
        Message.Utils.mk_user_message("send_after_delete"),
        remaining,
      ),
      after_delete,
      scheduled,
    );
  check(
    bool,
    "send dispatches instead of queueing",
    true,
    after.pending_dispatch_send == Some(remaining),
  );
  check(
    bool,
    "nothing queued",
    true,
    ChatSystem.Utils.find_chat(remaining, after.chat_system).
      pending_send_queue
    == [],
  );
};

let test_delete_chat_flushes_queue_of_remaining_chat = () => {
  let agent = with_busy_main(~seq=1, Agent.Utils.init());
  let deleted = agent.chat_system.current;
  let scheduled = ref([]);
  let agent =
    run_update(
      Agent.Update.Action.ChatSystemAction(
        ChatSystem.Update.Action.NewChat(
          agent.prompting.system_prompt,
          agent.prompting.dev_notes,
        ),
      ),
      agent,
      scheduled,
    );
  /* Sent in the new chat while the first chat's request was in flight. */
  let agent = with_chat_queue(agent, ["queued_behind_deleted_chat"]);
  let remaining = agent.chat_system.current;
  let after =
    run_update(
      Agent.Update.Action.ChatSystemAction(
        ChatSystem.Update.Action.DeleteChat(deleted),
      ),
      agent,
      scheduled,
    );
  check(
    bool,
    "FlushPendingSend scheduled for the remaining chat",
    true,
    List.mem(
      scheduled^,
      Agent.Update.Action.FlushPendingSend(remaining),
      ~equal=Poly.equal,
    ),
  );
  let after = drain_scheduled(after, scheduled, ~max_rounds=8);
  check(
    int,
    "queued message sent",
    1,
    count_substring(
      "queued_behind_deleted_chat",
      linear_contents(after, remaining),
    ),
  );
};

let system = (agent, action) =>
  run_update(ChatSystemAction(action), agent, ref([]));

let history_event =
    (
      ~selector=".history-chat-item-delete",
      ~repeat=false,
      agent,
      event_name,
      key,
    ) => {
  module H = Virtual_dom_test_helpers.Node_helpers;
  module J = Js_of_ocaml.Js;
  let ed = cell_editor();
  let model = ref(agent);
  let node =
    ChatView.view(
      ~globals=Globals.Model.init(~settings=Settings.Model.init, ()),
      ~agent_model=agent,
      ~agent_inject=
        a => {
          model := run_update(a, model^, ref([]));
          Virtual_dom.Vdom.Effect.Ignore;
        },
      ~signal=_ => Virtual_dom.Vdom.Effect.Ignore,
      ~code_with_statics=ed.editor,
      ~eval_result=ed.result,
    )
    |> H.unsafe_convert_exn;
  let noop = J.Unsafe.inject(J.wrap_callback(() => ()));
  H.trigger(
    H.select_first_exn(node, ~selector),
    ~event_name,
    ~extra_fields=[
      ("stopPropagation", noop),
      ("preventDefault", noop),
      ("key", J.Unsafe.inject(J.string(key))),
      ("repeat", J.Unsafe.inject(J.bool(repeat))),
    ],
  );
  model^;
};

let history_confirm = () => {
  let agent = system(Agent.Utils.init(), SwitchScreen(History));
  let id = agent.chat_system.current;
  let ask = history_event(agent, "onclick", "");
  check(
    bool,
    "first click keeps chat",
    true,
    Id.Map.mem(ask.chat_system.chat_map, id),
  );
  let kept = history_event(ask, "onkeydown", "Escape");
  check(
    bool,
    "Escape restores history",
    true,
    kept.chat_system.ui.active_screen == History,
  );
  let ask = history_event(kept, "onkeydown", "Enter");
  let repeated = history_event(~repeat=true, ask, "onkeydown", "Enter");
  check(
    bool,
    "holding Enter leaves the question open",
    true,
    repeated.chat_system.ui.active_screen == ConfirmDelete(id)
    && Id.Map.mem(repeated.chat_system.chat_map, id),
  );
  let after = history_event(repeated, "onkeydown", "Enter");
  check_chat_gone(after, id);
  check(
    bool,
    "fresh current",
    true,
    Id.Map.mem(after.chat_system.chat_map, after.chat_system.current),
  );
};

let history_keep = () => {
  let agent = system(Agent.Utils.init(), SwitchScreen(History));
  let ask = history_event(agent, "onclick", "");
  let kept =
    history_event(
      ~selector=".history-chat-item-delete + button",
      ask,
      "onkeydown",
      "Escape",
    );
  check(
    bool,
    "Escape on Keep restores history",
    true,
    kept.chat_system.ui.active_screen == History,
  );
  check(
    bool,
    "chat retained",
    true,
    Id.Map.mem(kept.chat_system.chat_map, agent.chat_system.current),
  );
};

let history_persistence = () => {
  let a = Agent.Utils.init();
  let ask = system(a, SwitchScreen(ConfirmDelete(a.chat_system.current)));
  let dismissed = (model: Agent.Model.t) =>
    model.chat_system.ui.active_screen == History;
  check(
    bool,
    "save dismisses",
    true,
    dismissed(Agent.Persistent.persist(ask)),
  );
  check(
    bool,
    "load dismisses",
    true,
    dismissed(Agent.Persistent.unpersist(ask)),
  );
};

let reopen_queue = () => {
  let a = with_busy_main(~seq=1, Agent.Utils.init());
  let b = with_chat_queue(system(a, NewChat("s", "d")), ["queued_b"]);
  let c = system(b, NewChat("s", "d"));
  let deleted = system(c, DeleteChat(a.chat_system.current));
  let scheduled = ref([]);
  let id = b.chat_system.current;
  let opened =
    run_update(ChatSystemAction(SwitchChat(id)), deleted, scheduled);
  let after = drain_scheduled(opened, scheduled, ~max_rounds=8);
  check(
    int,
    "sent once",
    1,
    count_substring("queued_b", linear_contents(after, id)),
  );
};

let delete_idle = () => {
  let a = with_busy_main(~seq=1, Agent.Utils.init());
  let b = system(a, NewChat("s", "d"));
  let after = system(b, DeleteChat(b.chat_system.current));
  check(
    bool,
    "send kept",
    true,
    after.awaiting_response == a.awaiting_response,
  );
};

let retry_owner = () => {
  module J = Js_of_ocaml.Js;
  let a = with_busy_main(~seq=3, Agent.Utils.init());
  let b = with_busy_main(~seq=3, Agent.Utils.init());
  let scheduled = ref([]);
  let timer =
    J.Unsafe.inject(
      J.wrap_callback((f, _) => {
        let _: unit = J.Unsafe.fun_call(f, [||]);
        0;
      }),
    );
  FakePage.with_props(FakePage.window, [("setTimeout", timer)], () => {
    ignore(
      run_update(RetryApiError(a.chat_system.current, 0, 3), a, scheduled),
    )
  });
  switch (scheduled^) {
  | [DoRetryApiSend(_, 0, 3) as retry] =>
    check(
      bool,
      "foreign retry ignored",
      true,
      phys_equal(b, run_update(retry, b, ref([]))),
    )
  | _ => fail("retry timer lost flight")
  };
};

let stream_settings = {
  let settings = Settings.Model.init;
  let llm: OpenRouter.AvailableLLMs.Model.llm_info = {
    id: "fake",
    name: "fake",
    pricing: {
      prompt: "0",
      completion: "0",
    },
    context_length: None,
    supports_reasoning: false,
  };
  {
    ...settings,
    agent_globals: {
      ...settings.agent_globals,
      api_key: Some("fake"),
      active_llm: Some(llm),
    },
  };
};

let stream_owners = () => {
  module J = Js_of_ocaml.Js;
  let xhr =
    J.Unsafe.eval_string(
      {|(function Request() {
    Request.sent = Request.sent || [];
    Request.sent.push(this);
    this.open = this.setRequestHeader = this.send = function(){};
    this.abort = function(){this.aborted = true;};
    this.aborted = false;
  })|},
    );
  let start = () => {
    let a = with_busy_main(~seq=1, Agent.Utils.init());
    Agent.Update.update(
      DoRetryApiSend(a.chat_system.current, 0, 1),
      a,
      cell_editor(),
      stream_settings,
      _ =>
      ()
    )
    |> fst;
  };
  FakePage.with_props(
    FakePage.window,
    [("XMLHttpRequest", xhr)],
    () => {
      let a = start();
      let b = start();
      let aborted = i =>
        J.to_bool(
          J.Unsafe.get(
            J.Unsafe.get(J.Unsafe.get(xhr, "sent"), i),
            "aborted",
          ),
        );
      ignore(run_update(StopAgenticLoop, a, ref([])));
      check(bool, "first request stopped", true, aborted(0));
      check(bool, "other request still running", false, aborted(1));
      ignore(run_update(StopAgenticLoop, b, ref([])));
      check(bool, "second handle retained", true, aborted(1));
    },
  );
};

/* Deletion removes just its chat and selects the newest survivor only if needed. */
let survivors =
    (before: ChatSystem.Model.t, deleted, after: ChatSystem.Model.t) => {
  let current = ChatSystem.Utils.find_chat(after.current, after);
  let others = Id.Map.remove(before.chat_map, deleted);
  !Id.Map.mem(after.chat_map, deleted)
  && Id.Map.mem(after.chat_map, after.current)
  && (
    Id.Map.is_empty(others)
      ? Id.Map.length(after.chat_map) == 1
      : Id.Map.equal(Poly.equal, others, after.chat_map)
        && (
          Id.equal(before.current, deleted)
            ? List.for_all(Id.Map.data(others), ~f=(c: Chat.Model.t) =>
                Float.(c.created_at <= current.created_at)
              )
            : Id.equal(before.current, after.current)
        )
  )
  || QCheck.Test.fail_report("survivors");
};

/* A late reply cannot change any conversation or interrupt a later send. */
let late_reply = (deleted, seq, a: Agent.Model.t) => {
  let scheduled = ref([]);
  let reply = mk_reply(~content="late", []);
  let b =
    run_update(HandleLLMResponse(reply, deleted, seq, 0), a, scheduled);
  Poly.equal(a.chat_system, b.chat_system)
  && Poly.equal(a.awaiting_response, b.awaiting_response)
  && List.is_empty(scheduled^)
  && b.pending_ignore_main_reply_seq
  == (a.main_llm_seq == seq ? None : a.pending_ignore_main_reply_seq)
  || QCheck.Test.fail_report("late_reply");
};

let delete_law = {
  let cases =
    QCheck.(
      triple(
        list_size(Gen.int_bound(5), int_bound(9)),
        int_bound(99),
        int_bound(99),
      )
    );
  let holds = ((extra, i, j)) => {
    let a =
      List.fold(
        extra,
        ~init=Agent.Utils.init(),
        ~f=(a, time) => {
          let a = system(a, NewChat("s", "d"));
          let c =
            ChatSystem.Utils.find_chat(a.chat_system.current, a.chat_system);
          {
            ...a,
            chat_system:
              ChatSystem.Utils.update_chat(
                {
                  ...c,
                  created_at: Float.of_int(time),
                },
                a.chat_system,
              ),
          };
        },
      );
    let ids = Id.Map.keys(a.chat_system.chat_map);
    let at = i => List.nth_exn(ids, i mod List.length(ids));
    let deleted = at(i);
    let seq = i + 1;
    let busy = with_busy_main(~seq, system(a, SwitchChat(deleted)));
    let before = system(busy, SwitchChat(at(j)));
    let after = system(before, DeleteChat(deleted));
    survivors(before.chat_system, deleted, after.chat_system)
    && (
      Option.is_none(after.awaiting_response)
      || QCheck.Test.fail_report("cancel")
    )
    && late_reply(deleted, seq, after)
    && late_reply(deleted, seq, with_busy_main(~seq=seq + 1, after));
  };
  QuickAndSlow.law(
    ~quick=5,
    ~count=300,
    "deletion preserves other chats and isolates late replies",
    cases,
    holds,
  );
};

let tests = [
  (
    "AgentControlFlow",
    [
      test_case("separate streams", `Quick, stream_owners),
      test_case("history_keep", `Quick, history_keep),
      test_case("history_persistence", `Quick, history_persistence),
      test_case("history_confirm", `Quick, history_confirm),
      test_case("reopen_queue", `Quick, reopen_queue),
      test_case("delete_idle", `Quick, delete_idle),
      test_case("retry_owner", `Quick, retry_owner),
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
        "DeleteChat: cancels the deleted chat's in-flight main request",
        `Quick,
        test_delete_chat_cancels_main_request,
      ),
      test_case(
        "DeleteChat: late tool-call reply for the deleted chat is dropped",
        `Quick,
        test_late_tool_call_reply_for_deleted_chat,
      ),
      test_case(
        "DeleteChat: late API error for the deleted chat is dropped",
        `Quick,
        test_late_api_error_for_deleted_chat,
      ),
      test_case(
        "DeleteChat: API retry after backoff for the deleted chat is dropped",
        `Quick,
        test_retry_after_backoff_for_deleted_chat,
      ),
      test_case(
        "DeleteChat: delayed retry leaves the new flight alone",
        `Quick,
        test_stale_retry,
      ),
      test_case(
        "DeleteChat: late compaction reply for the deleted chat is dropped",
        `Quick,
        test_late_compaction_reply_for_deleted_chat,
      ),
      test_case(
        "DeleteChat: a second stop cannot revive the old compaction",
        `Quick,
        test_superseded_compaction,
      ),
      test_case(
        "DeleteChat: in the phase-1/phase-2 gap cancels the pending dispatch",
        `Quick,
        test_delete_chat_in_dispatch_gap,
      ),
      test_case(
        "DeleteChat: sending in the remaining chat is not blocked",
        `Quick,
        test_send_in_remaining_chat_after_delete,
      ),
      test_case(
        "DeleteChat: flushes messages queued in the remaining chat",
        `Quick,
        test_delete_chat_flushes_queue_of_remaining_chat,
      ),
      test_case(
        "Stop during dispatch gap: stale DispatchSend does not consume replacement send",
        `Quick,
        test_stale_dispatch_does_not_consume_replacement_send,
      ),
    ]
    @ delete_law,
  ),
];
