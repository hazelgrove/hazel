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
  let restore_agent = (~live, agent: Agent.Model.t) => {
    let matches = (other: Agent.Model.t) =>
      Option.equal(Id.equal, agent.awaiting_response, other.awaiting_response)
      && Option.equal(
           Id.equal,
           agent.pending_dispatch_send,
           other.pending_dispatch_send,
         )
      && Option.equal(
           Id.equal,
           agent.compaction_in_progress,
           other.compaction_in_progress,
         )
      && Int.equal(agent.main_llm_seq, other.main_llm_seq)
      && Int.equal(agent.compaction_llm_seq, other.compaction_llm_seq);
    let chat_system = ChatSystem.Utils.dismiss(agent.chat_system);
    /* On a mode switch the source page can no longer vouch for the
       request. Queued work stays live until consumed or stopped. */
    let outstanding =
      Option.is_some(agent.compaction_in_progress)
      && AgentFlight.live(agent.compaction_llm_seq)
      || Agent.Model.main_request_pending(agent)
      && AgentFlight.live(agent.main_llm_seq);
    if (AgentSend.busy_for_send(agent) && !outstanding && !live(matches)) {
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

  let restore_scratch = (~from: Editors.Model.t, model: ScratchMode.Model.t) => {
    let live = matches =>
      switch (from) {
      | Scratch(m)
      | Documentation(m) =>
        List.exists(m.scratchpads, ~f=sp =>
          switch (sp.kind) {
          | Code({ agent, _ }) => matches(agent)
          | Drv(_) => false
          }
        )
      | Exercises(_)
      | Config(_)
      | Tutorial(_) => false
      };
    let scratchpads =
      ListUtil.map_keep(
        (sp: ScratchMode.Scratchpad.t) =>
          switch (sp.kind) {
          | Code(code) =>
            let agent = restore_agent(~live, code.agent);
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
    scratchpads;
  };

  /* Undo and redo replace the page without Editors.Update.update. */
  let restore = (~from: Model.state, state: Model.state): Model.state => {
    SampleAnchor.restore_focus();
    let restore_mode = (m: ScratchMode.Model.t, wrap) => {
      let scratchpads = restore_scratch(~from=from.editors, m);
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
    | Globals(Undo) =>
      switch (model.undo_stack) {
      | [] =>
        print_endline("Cannot undo");
        model |> Updated.raise_invalid_action;
      | [x, ...rest] =>
        Haz3lcore.FocusEffect.restore(x.model.focus);
        {
          ...x,
          model: {
            current: restore(~from=model.current, x.model.state),
            undo_stack: rest,
            redo_stack: [
              {
                ...x,
                model:
                  Model.{
                    state: model.current,
                    focus,
                  },
              },
              ...model.redo_stack,
            ],
          },
        };
      }
    | Globals(Redo) =>
      switch (model.redo_stack) {
      | [] =>
        print_endline("Cannot redo");
        model |> Updated.raise_invalid_action;
      | [x, ...rest] =>
        Haz3lcore.FocusEffect.restore(x.model.focus);
        {
          ...x,
          model: {
            current: restore(~from=model.current, x.model.state),
            undo_stack: [
              {
                ...x,
                model:
                  Model.{
                    state: model.current,
                    focus,
                  },
              },
              ...model.undo_stack,
            ],
            redo_stack: rest,
          },
        };
      }
    /* An undo entry holds the page, not what the store has for the other
       modes and the slides not opened, all of which an import replaces. So
       what came before it cannot be brought back. */
    | Globals(FinishImportAll(Some(_))) =>
      let current =
        Page.Update.update(
          ~import_log,
          ~get_log_and,
          ~schedule_action,
          action,
          model.current,
        );
      print_endline("Import All cannot be undone: undo history cleared");
      {
        ...current,
        model: {
          current: current.model,
          undo_stack: [],
          redo_stack: [],
        },
      };
    | action =>
      let current =
        Page.Update.update(
          ~import_log,
          ~get_log_and,
          ~schedule_action,
          action,
          model.current,
        );
      if (current.historic) {
        let new_stack = [
          {
            ...current,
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
            List.filteri(~f=(i, _) => i < capped_undo_stack_size, new_stack);
          } else {
            new_stack;
          };
        {
          ...current,
          model: {
            current: current.model,
            undo_stack,
            redo_stack: [],
          },
        };
      } else {
        {
          ...current,
          model: {
            current: current.model,
            undo_stack: model.undo_stack,
            redo_stack: model.redo_stack,
          },
        };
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
