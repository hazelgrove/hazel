open Alcotest;
open Haz3lcore;
open Language;
open Web;
open Test_AgentTools;

let agent_editor_at = z => {
  let statics =
    CachedStatics.init(
      ~settings=Settings.Model.init.core,
      ~is_dynamic_term=false,
      ~stitch=Fn.id,
      ~root=Exp,
      z,
    );
  CodeWithStatics.Model.mk(~statics, Editor.Model.mk(~root=Exp, z));
};

let agent_editor = code => agent_editor_at(mk_zipper(code));

let chat_view = (agent: AgentModel.Model.t, id) =>
  ChatSystem.Utils.find_chat(id, agent.chat_system).agent_view;

let apply_tool = (id, action, (agent, editor)) => {
  /* These tools run outside the page that would consume the request. */
  let force = CodeWithStatics.StaticsDebounce.force_on_next;
  let saved = force^;
  Fun.protect(
    ~finally=() => force := saved,
    () =>
      switch (
        AgentToolCallHandler.update(
          ~settings=Settings.Model.init,
          action,
          agent,
          editor,
          id,
        )
      ) {
      | Ok(state) => state
      | Error(Info(msg)) => fail(msg)
      },
  );
};

/* A name that disappears between tools starts collapsed when it returns. */
let replace_expanded_binding = () => {
  let agent = Agent.Utils.init();
  let id = agent.chat_system.current;
  let tool = apply_tool(id);
  let expanded =
    tool(
      AgentContextAction(Expand(["a"])),
      (agent, agent_editor("let a = 1 in 0")),
    );
  check(
    list(string),
    "expanded",
    ["a"],
    chat_view(fst(expanded), id).expanded_paths,
  );
  let force = CodeWithStatics.StaticsDebounce.force_on_next;
  let before = force^;
  let deleted =
    Fun.protect(
      ~finally=() => force := before,
      () => {
        force := false;
        let deleted =
          tool(EditorAction(Delete(BindingClause, "a")), expanded);
        check(bool, "no leaked statics request", false, force^);
        deleted;
      },
    );
  check(
    list(string),
    "last binding gone",
    [],
    chat_view(fst(deleted), id).expanded_paths,
  );
  let (agent, editor) =
    tool(InsertAtProgramBoundary(Before, "let a = 2 in"), deleted);
  check_rendered(
    "new definition",
    "let a = 2 in 0",
    render_zipper(editor.editor.state.zipper),
  );
  check_rendered(
    "replacement starts collapsed",
    "let a = ⋱ in 0",
    CompositionView.Public.print(editor.editor, chat_view(agent, id)),
  );
};

let refresh = (id, editor, agent) =>
  AgentUtils.update_context(
    ~session_mode=Settings.Model.init.agent_globals.session_mode,
    agent,
    editor,
    id,
  );

/* Context refresh drops a missing path but retains a name with new syntax ids. */
let refresh_expanded_bindings = () => {
  let agent = Agent.Utils.init();
  let id = agent.chat_system.current;
  let refresh = refresh(id);
  let editor = agent_editor("let a = 1 in let b = 2 in b");
  let (agent, _) =
    apply_tool(
      id,
      AgentContextAction(Expand(["a", "b"])),
      (agent, editor),
    );
  let renamed = agent_editor("let c = 1 in let b = 2 in b");
  let waiting = CodeWithStatics.Model.mk(renamed.editor);
  let agent = refresh(waiting, agent);
  check(
    list(string),
    "no statics yet",
    ["a", "b"],
    chat_view(agent, id).expanded_paths,
  );
  let deferred = {
    ...renamed,
    statics: {
      ...renamed.statics,
      catch_up: Some(_ => renamed.statics),
    },
  };
  let agent = refresh(deferred, agent);
  check(
    list(string),
    "deferred statics",
    ["a", "b"],
    chat_view(agent, id).expanded_paths,
  );
  let agent = refresh(renamed, agent);
  check(
    list(string),
    "only b can still expand",
    ["b"],
    chat_view(agent, id).expanded_paths,
  );
  let agent = refresh(renamed, agent) |> refresh(editor);
  check(
    list(string),
    "a stays collapsed",
    ["b"],
    chat_view(agent, id).expanded_paths,
  );
};

/* A boundary insert can make a formerly unique path ambiguous. */
let ambiguous_after_insert = () => {
  let agent = Agent.Utils.init();
  let id = agent.chat_system.current;
  let tool = apply_tool(id);
  let expanded =
    tool(
      AgentContextAction(Expand(["a", "b"])),
      (agent, agent_editor("let a = 1 in let b = 2 in b")),
    );
  let (agent, _) =
    tool(InsertAtProgramBoundary(Before, "let a = 3 in"), expanded);
  check(
    list(string),
    "only unambiguous paths survive",
    ["b"],
    chat_view(agent, id).expanded_paths,
  );
};

/* Only the diff reads the offered map for the old editor. Omit the
   definition there so the diff fails after the deletion has succeeded. */
let delete_with_incomplete_diff = (agent, id, editor: CodeWithStatics.Model.t) => {
  let settings = Settings.Model.init;
  let z = editor.editor.state.zipper;
  let info_map = editor.statics.info_map;
  let node =
    HighLevelNodeMap.Public.path_to_node(
      AgentContext.Utils.nodes(z, info_map),
      "a",
    );
  let rhs =
    CompositionView.Local.Utils.def_id_of_binding(node.info)
    |> Option.value_exn;
  let saved = CachedStatics.offered^;
  let force = CodeWithStatics.StaticsDebounce.force_on_next;
  let before = force^;
  Fun.protect(
    ~finally=
      () => {
        force := before;
        CachedStatics.offered := saved;
      },
    () => {
      force := false;
      CachedStatics.offered :=
        [
          {
            settings: settings.core,
            source: Zipper.unselect_and_zip(~erase_buffer=true, z),
            probes: Id.Map.empty,
            statics: {
              ...editor.statics,
              info_map: Id.Map.remove(info_map, rhs),
            },
          },
        ];
      let state =
        AgentToolExec.execute_one_tool_call(
          ~tool_call=
            Test_AgentUX.mk_tc(
              ~name="delete_binding_clause",
              ~args=mk_json_args([("path", "a")]),
            ),
          ~model=agent,
          ~cell_editor={
            editor,
            result: EvalResult.Model.init,
          },
          ~settings,
          ~chat_id=id,
        );
      check(bool, "edit succeeded before diff", true, force^);
      state;
    },
  );
};

/* A failed diff restores the expansion along with its binding. */
let failed_diff = () => {
  let agent = Agent.Utils.init();
  let id = agent.chat_system.current;
  let (agent, editor) =
    apply_tool(
      id,
      AgentContextAction(Expand(["a"])),
      (agent, agent_editor("let a = 1 in 0")),
    );
  let (agent, cell, msg) = delete_with_incomplete_diff(agent, id, editor);
  switch (msg.role) {
  | ToolResult({ success: false, _ }) => ()
  | _ => fail("expected failed diff")
  };
  check_rendered(
    "original code",
    "let a = 1 in 0",
    render_zipper(cell.model.editor.editor.state.zipper),
  );
  check(
    list(string),
    "original expansion",
    ["a"],
    chat_view(agent, id).expanded_paths,
  );
};

let refresh_outside_binding = () => {
  let z = Test_Editing.parse_zipper("(let a = ¦1 in a) + 2");
  let editor = agent_editor_at(z);
  let agent = Agent.Utils.init();
  let id = agent.chat_system.current;
  let (agent, _) =
    apply_tool(id, AgentContextAction(Expand(["a"])), (agent, editor));
  let agent = refresh(id, editor, agent);
  check(
    list(string),
    "expanded inside binding",
    ["a"],
    chat_view(agent, id).expanded_paths,
  );
  let outside =
    CodeWithStatics.Model.mk(
      ~statics=editor.statics,
      Editor.Model.mk(~root=Exp, Move.to_end(z)),
    );
  let agent = refresh(id, outside, agent);
  check(
    list(string),
    "still expanded outside binding",
    ["a"],
    chat_view(agent, id).expanded_paths,
  );
};

let tests = (
  "AgentHardening",
  [
    test_case("refresh outside binding", `Quick, refresh_outside_binding),
    test_case("a failed diff restores the expansion", `Quick, failed_diff),
    test_case(
      "replace an expanded binding",
      `Quick,
      replace_expanded_binding,
    ),
    test_case("refresh expanded paths", `Quick, refresh_expanded_bindings),
    test_case(
      "a boundary insert shadows a path",
      `Quick,
      ambiguous_after_insert,
    ),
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
        let code = "let a = 1 #( first; second )#; let b = 2";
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
  ],
);
