open Alcotest;
open Haz3lcore;
open Language;
open Web;
open Test_AgentTools;

let cell = code =>
  CellEditor.Model.mk(Editor.Model.mk(~root=Exp, mk_zipper(code)));

/* Capture the serialized request at the browser boundary. */
let capture = send => {
  open Js_of_ocaml;
  let xhr =
    Js.Unsafe.eval_string(
      {|(class {
    open() {} setRequestHeader() {} abort() {}
    send(body) { this.constructor.record(body); }
  })|},
    );
  let requests = ref([]);
  Js.Unsafe.set(
    xhr,
    "record",
    Js.wrap_callback(body => requests := [Js.to_string(body), ...requests^]),
  );
  FakePage.with_props(
    FakePage.window,
    [("XMLHttpRequest", xhr)],
    () => {
      let limit = AgentSend.max_eval_wait_attempts^;
      AgentSend.max_eval_wait_attempts := 0;
      let result =
        Fun.protect(send, ~finally=() =>
          AgentSend.max_eval_wait_attempts := limit
        );
      switch (requests^) {
      | [body] => (result, body)
      /* Any other request count breaks the one-dispatch contract. */
      | _ => fail("expected one outgoing assistant request")
      };
    },
  );
};

let configured: Settings.t = {
  ...Settings.Model.init,
  agent_globals: {
    ...Settings.Model.init.agent_globals,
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

[@deriving show({ with_path: false })]
type send =
  | Send
  | Retry
  | EmptyRetry;

let dispatch = (kind, agent: Agent.Model.t, cell) => {
  let id = agent.chat_system.current;
  let previous = agent.main_llm_seq;
  let ((agent, _), body) =
    capture(() =>
      switch (kind) {
      | Send =>
        AgentSend.handle_dispatch_send(
          id,
          {
            ...agent,
            pending_dispatch_send: Some(id),
          },
          cell,
          configured,
          _ =>
          ()
        )
      | Retry =>
        AgentSend.do_retry_api_send(id, 0, agent, cell, configured, _ => ())
      | EmptyRetry =>
        AgentSend.retry_empty_response(id, 0, agent, cell, configured, _ => ())
      }
    );
  check(int, "one request sequence step", previous + 1, agent.main_llm_seq);
  /* Retire the fake request before the next step. */
  ignore(
    AgentSend.stop_agentic_loop(
      {
        ...agent,
        awaiting_response: Some(id),
      },
      cell,
      _ =>
      ()
    ),
  );
  (
    {
      ...agent,
      awaiting_response: None,
    },
    body,
  );
};

let occurrences = (text, pattern) =>
  String.substr_index_all(text, ~pattern, ~may_overlap=false) |> List.length;

/* Each dispatch carries one context, with a single notice iff this
   chat has seen a previous revision and the user changed it. */
let notice_once = (label, expected, request) => {
  check(
    int,
    label ++ " context count",
    1,
    occurrences(request, "\\n<context>\\n"),
  );
  check(
    int,
    label,
    expected,
    occurrences(request, "The user edited the program."),
  );
};

let snapshot = (label, notices, agent, cell) => {
  let (agent, request) = dispatch(Send, agent, cell);
  notice_once(label, notices, request);
  agent;
};

let assistant_insert = (agent: Agent.Model.t, cell_editor) => {
  let chat_id = agent.chat_system.current;
  let (agent, update, msg) =
    AgentToolExec.execute_one_tool_call(
      ~tool_call={
        id: "ins",
        name: "insert_before",
        args: `Assoc([("code", `String("let x = 1 in"))]),
      },
      ~model=agent,
      ~cell_editor,
      ~settings=Settings.Model.init,
      ~chat_id,
    );
  switch (msg.role) {
  | ToolResult({
      success: true,
      before_text: Some(_),
      after_text: Some(_),
      _,
    }) =>
    ()
  /* Only a successful tool result with both snapshots exercises attribution. */
  | _ => fail("insert failed: " ++ msg.content)
  };
  (AgentUtils.append_message(~chat_id, msg, agent), update.model);
};

/* Only user changes since the previous snapshot appear, once, even across tool calls. */
let user_edits_once = () => {
  let first = snapshot("initial", 0, Agent.Utils.init(), cell("1"));
  let editor = cell("2");
  let chat = (agent: Agent.Model.t) =>
    ChatSystem.Utils.find_chat(agent.chat_system.current, agent.chat_system);
  let preview = (~for_compaction=false, agent) =>
    AgentUtils.llm_context_snapshot_text(
      ~for_compaction,
      ~session_mode=configured.agent_globals.session_mode,
      ~cell_result=editor.result,
      editor.editor,
      chat(agent),
    );
  let copied = preview(first);
  let (unsent, _) =
    AgentSend.do_retry_api_send(
      first.chat_system.current, 0, first, editor, Settings.Model.init, _ =>
      ()
    );
  let edited =
    snapshot("user edit after unconfigured retry", 1, unsent, editor);
  check(
    string,
    "copy previews the next request",
    Option.value_exn(chat(edited).context).content,
    copied,
  );
  check(
    string,
    "compaction omits the pending notice",
    preview(edited),
    preview(~for_compaction=true, first),
  );
  let retry = snapshot("unchanged retry", 0, edited, editor);
  let restored =
    Agent.Persistent.(persist(retry) |> sexp_of_t |> t_of_sexp |> unpersist);
  ignore(snapshot("edit after reload", 1, restored, cell("1")));
  let (agent, result) = assistant_insert(retry, cell("2"));
  ignore(snapshot("assistant only", 0, agent, result));
  ignore(snapshot("restore the pre-insert text", 1, agent, cell("2")));
  let (agent, result) = assistant_insert(retry, cell("3"));
  let sent = snapshot("user edit before tool", 1, agent, result);
  ignore(snapshot("unchanged after tool", 0, sent, result));
};

module Dispatch = {
  [@deriving show({ with_path: false })]
  type step =
    | Switch
    | Edit
    | Insert
    | Request(send);

  let steps = {
    QCheck.Gen.(
      QCheck.make(
        ~print=QCheck.Print.list(show_step),
        ~shrink=QCheck.Shrink.list,
        list_size(
          int_bound(10),
          oneof_list([
            Switch,
            Edit,
            Insert,
            Request(Send),
            Request(Retry),
            Request(EmptyRetry),
          ]),
        ),
      )
    );
  };

  /* Each edit uses fresh source, so a counter records all user changes.
     An insert changes the editor but leaves this counter alone. */
  let holds = steps => {
    let agent = Agent.Utils.init();
    let a = agent.chat_system.current;
    let chats =
      ChatSystem.Utils.new_chat(
        ~system_prompt=agent.prompting.system_prompt,
        ~dev_notes=agent.prompting.dev_notes,
        agent.chat_system,
      );
    let b = chats.current;
    let last_a = ref(None);
    let last_b = ref(None);
    let take = ((agent: Agent.Model.t, editor, revision), step) => {
      let at_a = Id.equal(agent.chat_system.current, a);
      switch (step) {
      | Switch =>
        let chat_system =
          ChatSystem.Utils.switch_chat(at_a ? b : a, agent.chat_system);
        (
          {
            ...agent,
            chat_system,
          },
          editor,
          revision,
        );
      | Edit => (agent, cell(Int.to_string(revision + 1)), revision + 1)
      | Insert =>
        let (agent, editor) = assistant_insert(agent, editor);
        (agent, editor, revision);
      | Request(kind) =>
        let (agent, request) = dispatch(kind, agent, editor);
        let last = at_a ? last_a : last_b;
        let changed = Option.exists(last^, ~f=prior => prior != revision);
        notice_once(show_step(step), changed ? 1 : 0, request);
        last := Some(revision);
        (agent, editor, revision);
      };
    };
    ignore(
      List.fold(
        steps,
        ~init=(
          {
            ...agent,
            chat_system: chats,
          },
          cell("1"),
          1,
        ),
        ~f=take,
      ),
    );
    true;
  };

  let tests =
    QuickAndSlow.law(
      ~quick=2,
      ~count=40,
      "each dispatch reports user changes once",
      steps,
      holds,
    );
};

let tests = (
  "AgentHardening",
  [
    test_case("other chats observe assistant writes", `Quick, () => {
      Dispatch.(
        ignore(
          holds([
            Request(Send),
            Switch,
            Request(Send),
            Insert,
            Switch,
            Request(Send),
            Edit,
            Switch,
            Insert,
            Request(Send),
            Switch,
            Request(Send),
            Request(Send),
          ]),
        )
      )
    }),
    test_case("both retry paths observe fresh edits", `Quick, () => {
      Dispatch.(
        ignore(
          holds([
            Request(Send),
            Edit,
            Request(EmptyRetry),
            Request(EmptyRetry),
            Edit,
            Request(Retry),
            Request(Retry),
          ]),
        )
      )
    }),
    test_case("report user edits once per context", `Quick, user_edits_once),
    test_case(
      "old saved tool result remains readable",
      `Quick,
      () => {
        let result =
          AgentToolResult.mk_skipped({
            id: "old",
            name: "edit",
            args: `Null,
          });
        let legacy =
          switch (AgentToolResult.sexp_of_tool_result(result)) {
          | Sexplib.Sexp.List(fields) =>
            Sexplib.Sexp.List(
              List.filter(
                ~f=
                  fun
                  | Sexplib.Sexp.List([
                      Sexplib.Sexp.Atom("content_is_payload"),
                      ..._,
                    ]) =>
                    false
                  | _ => true,
                fields,
              ),
            )
          | s => s
          };
        ignore(AgentToolResult.tool_result_of_sexp(legacy));
      },
    ),
    test_case(
      "large valid boundary insert uses batch parser",
      `Quick,
      () => {
        let code =
          "let big = ["
          ++ String.concat(~sep=", ", List.init(850, ~f=string_of_int))
          ++ "] in";
        check(
          bool,
          "batch parser accepts this code",
          true,
          Option.is_some(FastParse.of_text(~root=Exp, code)),
        );
        switch (run_insert_at_program_boundary("?", Before, code)) {
        | Ok(_) => ()
        | Error(e) => fail(Action.Failure.show(e))
        };
      },
    ),
    /* How its cost grows is checked in bench/scaling ("labeled tuple"). */
    test_case(
      "A large tuple with labels is inserted too",
      `Quick,
      () => {
        let code =
          "let big = ("
          ++ String.concat(
               ~sep=", ",
               List.init(500, ~f=i => Printf.sprintf("l%d=%d", i, i)),
             )
          ++ ") in";
        check(
          bool,
          "batch parser accepts this code",
          true,
          Option.is_some(FastParse.of_text(~root=Exp, code)),
        );
        switch (run_insert_at_program_boundary("?", Before, code)) {
        | Ok(_) => ()
        | Error(e) => fail(Action.Failure.show(e))
        };
      },
    ),
    test_case(
      "member comment semicolon is preserved",
      `Quick,
      () => {
        let code = "let a = 1 # first; second #; let b = 2";
        let actual =
          apply_and_render(
            "let m = { let x = 0 } in m",
            Insert(After, "m/x", code),
          );
        check_rendered(
          "comment preserved",
          "let m = { let x = 0; " ++ code ++ " } in m",
          actual,
        );
      },
    ),
    test_case(
      "offered statics respects disabling statics",
      `Quick,
      () => {
        let z = mk_zipper("let a = 1 in a");
        let st =
          CachedStatics.init(
            ~settings=CoreSettings.on,
            ~stitch=x => x,
            ~root=Exp,
            ~is_dynamic_term=false,
            z,
          );
        CachedStatics.offer(~settings=CoreSettings.on, z, st);
        let m =
          CodeWithStatics.Model.mk(
            ~statics=st,
            Editor.Model.mk(~root=Exp, z),
          );
        let m =
          CodeWithStatics.Update.calculate(
            ~settings={
              ...CoreSettings.on,
              statics: false,
            },
            ~is_edited=true,
            ~statics_mode=Force,
            ~stitch=x => x,
            ~dynamics=Language.Dynamics.Map.empty,
            ~is_dynamic_term=false,
            m,
          );
        check(
          bool,
          "statics disabled",
          true,
          Id.Map.is_empty(m.statics.info_map),
        );
        CachedStatics.offered := [];
      },
    ),
    test_case(
      "unrelated module hole survives an edit",
      `Quick,
      () => {
        let code = "let m = { let x = 1; ?; let y = 2 } in let z = 0 in z";
        let actual = apply_and_render(code, Update(Definition, "z", "1"));
        check_rendered(
          "hole preserved",
          "let m = { let x = 1; ?; let y = 2 } in let z = 1 in z",
          actual,
        );
      },
    ),
    test_case(
      "edited program must not count old evaluation as settled",
      `Quick,
      () => {
        CachedStatics.offered := [];
        let settings = CoreSettings.on;
        let ce =
          CellEditor.Model.mk(
            Editor.Model.mk(~root=Exp, mk_zipper("let a = 1 in a")),
          );
        let ce =
          CellEditor.Update.calculate(
            ~settings,
            ~is_edited=true,
            ~statics_mode=Force,
            ~queue_worker=None,
            ~stitch=x => x,
            ce,
          );
        check(
          bool,
          "initial evaluation settled",
          true,
          AgentSend.eval_settled(ce.result),
        );
        let agent = Agent.Utils.init();
        let editor =
          switch (
            AgentToolCallHandler.update(
              ~settings={
                ...Settings.Model.init,
                core: settings,
              },
              EditorAction(Update(Definition, "a", "2")),
              agent,
              ce.editor,
              agent.chat_system.current,
            )
          ) {
          | Ok((_, editor)) => editor
          | Error(_) => fail("edit failed")
          };
        let requests = ref([]);
        let statics_mode =
          CodeWithStatics.StaticsDebounce.consume(
            ~is_edited=true, ~schedule_refresh=() =>
            fail("agent edit was debounced")
          );
        check(
          bool,
          "agent edit forces statics",
          true,
          StaticsMode.equal(statics_mode, Force),
        );
        let ce =
          CellEditor.Update.calculate(
            ~settings,
            ~is_edited=true,
            ~statics_mode,
            ~queue_worker=
              Some(
                r => {
                  requests := [r, ...requests^];
                  WorkerClient.new_request_id();
                },
              ),
            ~stitch=x => x,
            {
              ...ce,
              editor,
            },
          );
        check(int, "evaluation request queued", 1, List.length(requests^));
        check(
          bool,
          "edited evaluation is pending",
          false,
          AgentSend.eval_settled(ce.result),
        );
      },
    ),
    test_case(
      "unrelated module layout survives a definition edit",
      `Quick,
      () => {
        let code = "let m = {\n  let x = 1;\n  let y = 2\n} in let z = 0 in z";
        let actual = apply_and_render(code, Update(Definition, "z", "1"));
        check_rendered_exact(
          "unrelated module",
          "let m = {\n  let x = 1;\n  let y = 2\n} in let z = 1 in z",
          actual,
        );
      },
    ),
    test_case(
      "statics handoff rejects changed tokens with the same IDs",
      `Quick,
      () => {
        let z = mk_zipper("let a = 1 in a + 1");
        let st =
          CachedStatics.init(
            ~settings=CoreSettings.on,
            ~stitch=x => x,
            ~root=Exp,
            ~is_dynamic_term=false,
            z,
          );
        CachedStatics.offer(~settings=CoreSettings.on, z, st);
        let z =
          ZipperBase.MapPiece.go(
            p =>
              switch (p) {
              | Tile(t) when Poly.equal(t.form, Form.Tok("1")) => [
                  Tile({
                    ...t,
                    form: Form.Tok("true"),
                  }),
                ]
              | p => [p]
              },
            z,
          );
        let m =
          CodeWithStatics.Model.mk(
            ~statics=st,
            Editor.Model.mk(~root=Exp, z),
          );
        let m =
          CodeWithStatics.Update.calculate(
            ~settings=CoreSettings.on,
            ~is_edited=true,
            ~statics_mode=Force,
            ~stitch=x => x,
            ~dynamics=Language.Dynamics.Map.empty,
            ~is_dynamic_term=false,
            m,
          );
        check(
          bool,
          "changed program has type errors",
          true,
          !List.is_empty(m.statics.error_ids),
        );
        CachedStatics.offered := [];
      },
    ),
    test_case(
      "agent context refreshes when statics arrive",
      `Quick,
      () => {
        let z = mk_zipper("let a = missing in a");
        let editor = CodeWithStatics.Model.mk(Editor.Model.mk(~root=Exp, z));
        let agent = Agent.Utils.init();
        let chat_id = agent.chat_system.current;
        let agent =
          AgentUtils.update_context(
            ~session_mode=Settings.Model.init.agent_globals.session_mode,
            agent,
            editor,
            chat_id,
          );
        let statics =
          CachedStatics.init(
            ~settings=CoreSettings.on,
            ~stitch=x => x,
            ~root=Exp,
            ~is_dynamic_term=false,
            z,
          );
        let agent =
          AgentUtils.update_context(
            ~session_mode=Settings.Model.init.agent_globals.session_mode,
            agent,
            {
              ...editor,
              statics,
            },
            chat_id,
          );
        let content =
          ChatSystem.Utils.find_chat(chat_id, agent.chat_system)
          |> Chat.Utils.get
          |> List.map(~f=(m: Message.Model.t) => m.content)
          |> String.concat(~sep="\n");
        check(
          bool,
          "diagnostics alone are not edits",
          false,
          String.is_substring(
            content,
            ~substring="The user edited the program.",
          ),
        );
        check(
          bool,
          "new errors appear in context",
          true,
          Util.StringUtil.plain_search("not bound", content, 0) >= 0,
        );
      },
    ),
    test_case(
      "send waits for pending statics even with a settled old result",
      `Quick,
      () => {
        let agent = Agent.Utils.init();
        let chat_id = agent.chat_system.current;
        let agent = {
          ...agent,
          pending_dispatch_send: Some(chat_id),
        };
        let ce =
          CellEditor.Model.mk(
            Editor.Model.mk(~root=Exp, mk_zipper("let a = 1 in a")),
          );
        let ce =
          CellEditor.Update.calculate(
            ~settings=CoreSettings.on,
            ~is_edited=true,
            ~statics_mode=Force,
            ~queue_worker=None,
            ~stitch=x => x,
            ce,
          );
        let saved_budget = AgentSend.max_eval_wait_attempts^;
        let saved_attempts = AgentSend.eval_wait_attempts^;
        Fun.protect(
          ~finally=
            () => {
              AgentSend.max_eval_wait_attempts := saved_budget;
              AgentSend.eval_wait_attempts := saved_attempts;
              CodeWithStatics.StaticsDebounce.force_on_next := false;
            },
          () => {
            AgentSend.max_eval_wait_attempts := 3;
            List.iter(
              ~f=
                dynamics => {
                  CodeWithStatics.StaticsDebounce.force_on_next := true;
                  AgentSend.eval_wait_attempts := 0;
                  let settings = {
                    ...Settings.Model.init,
                    core: {
                      ...CoreSettings.on,
                      dynamics,
                    },
                  };
                  let scheduled = ref([]);
                  let (agent, _) =
                    AgentSend.handle_dispatch_send(
                      chat_id, agent, ce, settings, a =>
                      scheduled := [a, ...scheduled^]
                    );
                  check(
                    bool,
                    "send remains pending",
                    true,
                    Option.equal(
                      Id.equal,
                      agent.pending_dispatch_send,
                      Some(chat_id),
                    ),
                  );
                  check(int, "retry scheduled", 1, List.length(scheduled^));
                },
              [true, false],
            );
          },
        );
      },
    ),
  ]
  @ Dispatch.tests,
);
