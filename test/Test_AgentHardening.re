open Alcotest;
open Haz3lcore;
open Language;
open Web;
open Test_AgentTools;

let tests = (
  "AgentHardening",
  [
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
            ~run=Unsettled,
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
            ~queue_worker=Some(r => requests := [r, ...requests^]),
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
            ~run=Unsettled,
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
    test_case(
      "agent probe removal drops dead focus and pin",
      `Quick,
      () => {
        let settings = {
          ...Settings.Model.init,
          core: CoreSettings.on,
        };
        let ce =
          CellEditor.Model.mk(
            Editor.Model.mk(
              ~root=Exp,
              mk_zipper("let f(x) = x + 1 in let y = f(2) in y"),
            ),
          )
          |> CellEditor.Update.calculate(
               ~settings=CoreSettings.on,
               ~is_edited=true,
               ~statics_mode=Force,
               ~queue_worker=None,
               ~stitch=x =>
               x
             );
        let agent = Agent.Utils.init();
        let run_tool = (action, editor) =>
          switch (
            AgentToolCallHandler.update(
              ~settings,
              action,
              agent,
              editor,
              agent.chat_system.current,
            )
          ) {
          | Ok((_, editor)) => editor
          | Error(_) => fail("probe tool failed")
          };
        /* Place a manual probe on y's definition (`f(2)`), then focus & pin it. */
        let placed = run_tool(ProbeAction(PlaceProbe(["y"])), ce.editor);
        let manuals = placed.editor.state.zipper.refractors.manuals;
        check(int, "one manual probe placed", 1, List.length(manuals));
        let (probe_id, _) = List.hd_exn(manuals);
        let focused = {
          ...placed,
          editor: {
            ...placed.editor,
            state: {
              ...placed.editor.state,
              zipper:
                Zipper.update_refractors(placed.editor.state.zipper, r =>
                  {
                    ...r,
                    sample_focus: {
                      probe: Some(probe_id),
                      calls: [probe_id],
                      index: 0,
                      pinned: Some([probe_id]),
                    },
                  }
                ),
            },
          },
        };
        /* RemoveProbe clears both the probe and its dead focus/pin. */
        let removed = run_tool(ProbeAction(RemoveProbe(["y"])), focused);
        let r = removed.editor.state.zipper.refractors;
        check(int, "probe removed", 0, List.length(r.manuals));
        check(
          bool,
          "dead focus cleared",
          true,
          Option.is_none(r.sample_focus.probe),
        );
        check(
          bool,
          "dead pin cleared",
          true,
          Option.is_none(r.sample_focus.pinned),
        );
        /* ToggleProbe places a probe, and toggling again removes it cleanly. */
        let toggled_on = run_tool(ProbeAction(ToggleProbe(["y"])), removed);
        check(
          int,
          "toggled probe on",
          1,
          List.length(toggled_on.editor.state.zipper.refractors.manuals),
        );
        let toggled_off =
          run_tool(ProbeAction(ToggleProbe(["y"])), toggled_on);
        check(
          int,
          "toggled probe off",
          0,
          List.length(toggled_off.editor.state.zipper.refractors.manuals),
        );
      },
    ),
  ],
);
