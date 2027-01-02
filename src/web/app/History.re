open Util;

let capped_undo_stack_size = 250;

module Model = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type state = Page.Model.t;

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type entry = {
    state,
    focus: option(Haz3lcore.FocusEffect.snapshot),
  };

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    current: state,
    undo_stack: list(Updated.t(entry)),
    redo_stack: list(Updated.t(entry)),
  };

  let equal = phys_equal;

  let load = () => {
    current: Page.Store.load(),
    undo_stack: [],
    redo_stack: [],
  };

  let reset = () => {
    current: Page.Model.reset(),
    undo_stack: [],
    redo_stack: [],
  };
};

module Update = {
  open Updated;

  /* Undo restores transcripts. A timer or HTTP callback that was
     consumed or cancelled since the snapshot cannot be recreated. */
  let restore_agent = (agent: Agent.Model.t) => {
    let chat_system = ChatSystem.Utils.dismiss(agent.chat_system);
    /* Another slide may still hold the same waiting flag after its reply
       was discarded. Only registered work can still deliver an action. */
    let outstanding =
      Option.is_some(agent.compaction_in_progress)
      && AgentFlight.live(agent.compaction_llm_seq)
      || Agent.Model.main_request_pending(agent)
      && AgentFlight.live(agent.main_llm_seq);
    if (AgentSend.busy_for_send(agent) && !outstanding) {
      {
        ...Agent.Model.reset_transients(agent),
        awaiting_response: None,
        restore_editor_state: agent.restore_editor_state,
        tools_view_expanded: agent.tools_view_expanded,
      };
    } else if (phys_equal(chat_system, agent.chat_system)) {
      agent;
    } else {
      {
        ...agent,
        chat_system,
      };
    };
  };

  let restore_scratch = (model: ScratchMode.Model.t) =>
    ListUtil.map_keep(
      (sp: ScratchMode.Scratchpad.t) =>
        switch (sp.kind) {
        | Code(code) =>
          let agent = restore_agent(code.agent);
          phys_equal(agent, code.agent)
            ? sp
            : {
              ...sp,
              kind:
                Code({
                  ...code,
                  agent,
                }),
            };
        | Drv(_) => sp
        },
      model.scratchpads,
    );

  /* Undo and redo replace the page without Editors.Update.update. */
  let restore = (~from: Model.state, state: Model.state): Model.state => {
    SampleAnchor.restore_focus();
    let restore_mode = (m: ScratchMode.Model.t, wrap) => {
      let scratchpads = restore_scratch(m);
      phys_equal(scratchpads, m.scratchpads)
        ? state
        : {
          ...state,
          editors:
            wrap({
              ...m,
              scratchpads,
            }),
        };
    };
    let state =
      switch (state.editors) {
      | Scratch(m) => restore_mode(m, x => Scratch(x))
      | Documentation(m) => restore_mode(m, x => Documentation(x))
      | Exercises(_)
      | Config(_)
      | Tutorial(_) => state
      };
    Editors.Store.save_left(~from=from.editors, state.editors);
    Page.Model.keep_environment(~from, state);
  };

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = Page.Update.t;

  let navigate = (~focus, ~undo, model: Model.t) => {
    let (source, destination) =
      undo
        ? (model.undo_stack, model.redo_stack)
        : (model.redo_stack, model.undo_stack);
    switch (source) {
    | [] =>
      print_endline(undo ? "Cannot undo" : "Cannot redo");
      model |> Updated.raise_invalid_action;
    | [{ model: entry, _ } as x, ...rest] =>
      WorkerClient.cancel();
      Haz3lcore.FocusEffect.restore(entry.focus);
      let current = restore(~from=model.current, entry.state);
      let left =
        Model.{
          state: model.current,
          focus,
        };
      let destination = [
        {
          ...x,
          model: left,
        },
        ...destination,
      ];
      {
        ...x,
        model:
          Model.{
            current,
            undo_stack: undo ? rest : destination,
            redo_stack: undo ? destination : rest,
          },
      };
    };
  };

  [@deriving (show({ with_path: false }), sexp, yojson)]
  let update =
      (
        ~import_log,
        ~get_log_and,
        ~schedule_action: t => unit,
        action: t,
        model: Model.t,
      )
      : Updated.t(Model.t) => {
    let focus = Haz3lcore.FocusEffect.capture();
    /* Retire work when its action leaves the queue, even if the active
       page refuses it. Handling it may register a new wait for the same id. */
    switch (action) {
    | Editors(Scratch(AgentAction(a))) =>
      Option.iter(AgentAction.completed_flight(a), ~f=AgentFlight.finish)
    /* Only agent actions can complete work registered with AgentFlight. */
    | _ => ()
    };
    switch (action) {
    | Globals(Undo) => navigate(~focus, ~undo=true, model)
    | Globals(Redo) => navigate(~focus, ~undo=false, model)
    /* Undo and redo restore snapshots. All other actions go through Page,
       which tells us whether to record the previous state. */
    | action =>
      let updated =
        Page.Update.update(
          ~import_log,
          ~get_log_and,
          ~schedule_action,
          action,
          model.current,
        );
      let* current = updated;
      switch (action) {
      /* Only a successful import replaces stored pages outside the snapshot,
         so the earlier history cannot be restored. */
      | Globals(FinishImportAll(Some(_))) when updated.is_edit =>
        print_endline("Import All cannot be undone: undo history cleared");
        Model.{
          current,
          undo_stack: [],
          redo_stack: [],
        };
      /* Page owns the history decision for every other update, including
         a rejected import, which returns a quiet update. */
      | _ =>
        if (updated.historic) {
          let new_stack = [
            {
              ...updated,
              model:
                Model.{
                  state: model.current,
                  focus,
                },
            },
            ...model.undo_stack,
          ];
          let undo_stack =
            if (model.current.globals.settings.cap_undo_stack) {
              List.filteri(
                ~f=(i, _) => i < capped_undo_stack_size,
                new_stack,
              );
            } else {
              new_stack;
            };
          Model.{
            current,
            undo_stack,
            redo_stack: [],
          };
        } else {
          {
            ...model,
            current,
          };
        }
      };
    };
  };

  let calculate =
      (
        ~schedule_action: t => unit,
        ~is_edited: bool,
        ~dynamics,
        model: Model.t,
      )
      : Model.t => {
    let current =
      model.current
      |> Page.Update.calculate(~schedule_action, ~is_edited, ~dynamics);
    /* Undo/redo depth for the Editor & Memory panel. Ordered after the calculate
       above, which syncs PerfMetrics' gating for this frame. */
    PerfMetrics.record_history(
      ~undo=model.undo_stack,
      ~redo=model.redo_stack,
    );
    {
      current,
      undo_stack: model.undo_stack,
      redo_stack: model.redo_stack,
    };
  };
};

module View = {
  let view =
      (~get_log_and, ~inject: Update.t => Ui_effect.t(unit), model: Model.t) => {
    Page.View.view(~get_log_and, ~inject, model.current);
  };
};
