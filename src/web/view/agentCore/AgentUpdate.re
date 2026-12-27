open Util;
open Haz3lcore;
open AgentResult;
open AgentModel;

module ToolUtils = AgentToolUtils;
module Utils = AgentUtils;

module Action = AgentAction;

/* Re-exported for external callers/tests ([Agent.Update.*]). */
let defer_dispatch_send = AgentSend.defer_dispatch_send;
let defer_eval_wait = AgentSend.defer_eval_wait;
let max_eval_wait_attempts = AgentSend.max_eval_wait_attempts;
let tool_allowed_in_mode = AgentSend.tool_allowed_in_mode;
let backoff_ms = AgentSend.backoff_ms;
let format_api_error_content = AgentSend.format_api_error_content;

/* The chat an action is about, if it names one. */
let chat_of = (action: Action.t): option(Id.t) =>
  switch (action) {
  | ChatSystemAction(ChatAction(_, chat_id))
  | SendMessage(_, chat_id)
  | DispatchSend(chat_id)
  | HandleLLMResponse(_, chat_id, _, _)
  | HandleCompactionLLMReply(_, chat_id, _)
  | HandleChatNamingResponse(_, chat_id)
  | ApiErrorResponse(chat_id, _, _)
  | RetryApiError(chat_id, _)
  | DoRetryApiSend(chat_id, _)
  | RetryEmptyResponse(chat_id, _)
  | RequestForcedCompaction(chat_id)
  | FlushPendingSend(chat_id)
  | RunSlashCommandCost(chat_id)
  | RunSlashCommandHelp(chat_id)
  | RunSlashCommandShowKey(chat_id)
  | RunSlashCommandFetchCredits(chat_id)
  | RunSlashCommandFetchUsage(chat_id)
  | AppendSlashCommandOutput(chat_id, _)
  | StreamDelta(chat_id, _, _, _) => Some(chat_id)
  | ChatSystemAction(
      SwitchChat(_) | NewChat(_) | DeleteChat(_) | SwitchScreen(_) |
      SaveTextBoxContent(_) |
      SlashMenuAdjustSelection(_),
    )
  | StopAgenticLoop
  | LoadTimelineSegment(_)
  | RestoreOriginal
  | LoadSegmentIntoEditor(_)
  | SetActiveTimelineNode(_)
  | SetToolEnabled(_)
  | SetToolsInCategoryEnabled(_)
  | ToggleToolsViewExpanded(_) => None
  };

/* Forgets whatever is in flight for a chat that this model does not have: it
   was deleted, or the answer arrived on another slide. */
let release_chat = (chat_id: Id.t, model: Model.t): Model.t => {
  let drop = (pending: option(Id.t)) =>
    Option.equal(Id.equal, pending, Some(chat_id)) ? None : pending;
  /* the streamed text is shown under whichever chat is awaited */
  let model =
    Option.equal(Id.equal, model.awaiting_response, Some(chat_id))
      ? AgentUtils.clear_pending_assistant_stream(model) : model;
  {
    ...model,
    awaiting_response: drop(model.awaiting_response),
    pending_dispatch_send: drop(model.pending_dispatch_send),
    compaction_in_progress: drop(model.compaction_in_progress),
  };
};

/* `update`, for an action whose chat, if any, is one of `model`'s. */
let update_present =
    (
      action: Action.t,
      model: Model.t,
      editor: CellEditor.Model.t,
      settings: Settings.t,
      schedule_action: Action.t => unit,
    )
    : (Model.t, Updated.t(CellEditor.Model.t)) => {
  switch (action) {
  | ChatSystemAction(chat_archive_action) =>
    let chat_system =
      ChatSystem.Update.update(chat_archive_action, model.chat_system);
    switch (chat_system) {
    | Ok(chat_system) => (
        {
          ...model,
          chat_system,
        },
        editor |> Updated.return,
      )
    | Error(error) =>
      failwith(
        switch (error) {
        | Failure.Info(msg) => msg
        },
      )
    };
  | SendMessage(message, chat_id) =>
    AgentSend.send_message(message, chat_id, model, editor, schedule_action)
  | DispatchSend(chat_id) =>
    AgentSend.handle_dispatch_send(
      chat_id,
      model,
      editor,
      settings,
      schedule_action,
    )
  | StopAgenticLoop =>
    AgentSend.stop_agentic_loop(model, editor, schedule_action)
  | FlushPendingSend(chat_id) =>
    AgentSend.flush_pending_send(chat_id, model, editor, schedule_action)
  | HandleLLMResponse(reply, chat_id, flight_seq, elapsed_ms) =>
    let (m, e) =
      AgentResponse.handle_llm_response(
        reply,
        chat_id,
        flight_seq,
        elapsed_ms,
        model,
        editor,
        settings,
        schedule_action,
      );
    AgentSend.schedule_flush_pending_if_idle_for_chat(
      m,
      chat_id,
      schedule_action,
    );
    (m, e);
  | HandleCompactionLLMReply(reply, chat_id, flight_seq) =>
    let (m, e) =
      AgentCompaction.handle_compaction_reply(
        reply,
        chat_id,
        flight_seq,
        model,
        editor,
      );
    AgentSend.schedule_flush_pending_if_idle_for_chat(
      m,
      chat_id,
      schedule_action,
    );
    (m, e);
  | RequestForcedCompaction(chat_id) =>
    let model' =
      AgentCompaction.maybe_start_compaction(
        ~manual=true,
        ~model,
        ~chat_id,
        ~settings,
        ~schedule_action,
        ~cell_editor=editor,
      );
    (model', editor |> Updated.return);
  | AppendSlashCommandOutput(chat_id, payload) =>
    let content: string =
      switch (payload) {
      | CostOutput(p) => AgentSlashFormat.cost_fallback_text(p)
      | CreditsOutput(p) => AgentSlashFormat.credits_fallback_text(p)
      | UsageOutput(p) => AgentSlashFormat.usage_fallback_text(p)
      | KeyOutput(k) => AgentSlashFormat.key_fallback_text(k)
      | HelpOutput(p) => AgentSlashFormat.help_fallback_text(p)
      | Notice(s) => s
      | SlashError(s) => s
      };
    let msg =
      Message.Utils.mk_slash_command_output_message(~payload, ~content);
    (Utils.append_message(~chat_id, msg, model), editor |> Updated.return);
  /* These only schedule AppendSlashCommandOutput; the model does not change. */
  | RunSlashCommandHelp(chat_id) =>
    schedule_action(
      Action.AppendSlashCommandOutput(
        chat_id,
        HelpOutput(ChatSlashCommands.help_payload()),
      ),
    );
    (model, editor |> Updated.return_quiet(~logged=true));
  | RunSlashCommandCost(chat_id) =>
    let chat = ChatSystem.Utils.find_chat(chat_id, model.chat_system);
    let payload =
      AgentSlashFormat.cost_payload(
        ~chat,
        ~active_llm=settings.agent_globals.active_llm,
      );
    schedule_action(
      Action.AppendSlashCommandOutput(chat_id, CostOutput(payload)),
    );
    (model, editor |> Updated.return_quiet(~logged=true));
  | RunSlashCommandShowKey(chat_id) =>
    let key = Option.value(settings.agent_globals.api_key, ~default="");
    schedule_action(
      Action.AppendSlashCommandOutput(chat_id, KeyOutput(key)),
    );
    (model, editor |> Updated.return_quiet(~logged=true));
  | RunSlashCommandFetchCredits(chat_id) =>
    switch (settings.agent_globals.api_key) {
    | None =>
      schedule_action(
        Action.AppendSlashCommandOutput(
          chat_id,
          SlashError("Set an OpenRouter API key first."),
        ),
      );
      (model, editor |> Updated.return_quiet(~logged=true));
    | Some(api_key) =>
      AgentSlashFormat.fetch_credits_for_slash(
        ~api_key,
        ~chat_id,
        ~schedule_action,
      );
      (model, editor |> Updated.return_quiet(~logged=true));
    }
  | RunSlashCommandFetchUsage(chat_id) =>
    switch (settings.agent_globals.api_key) {
    | None =>
      schedule_action(
        Action.AppendSlashCommandOutput(
          chat_id,
          SlashError("Set an OpenRouter API key first."),
        ),
      );
      (model, editor |> Updated.return_quiet(~logged=true));
    | Some(api_key) =>
      AgentSlashFormat.fetch_key_for_slash(
        ~api_key,
        ~chat_id,
        ~schedule_action,
      );
      (model, editor |> Updated.return_quiet(~logged=true));
    }
  | HandleChatNamingResponse(title, chat_id) =>
    let chat_system =
      ChatSystem.Update.update(
        ChatSystem.Update.Action.ChatAction(
          Chat.Update.Action.SetTitle(title),
          chat_id,
        ),
        model.chat_system,
      )
      |> ChatSystem.Update.get;
    (
      {
        ...model,
        chat_system,
      },
      editor |> Updated.return(~historic=false, ~scroll=Never),
    );
  | ApiErrorResponse(chat_id, api_error_message, origin) =>
    AgentSend.handle_api_error_response(
      chat_id,
      api_error_message,
      origin,
      model,
      editor,
      schedule_action,
    )
  | RetryApiError(chat_id, attempt) =>
    AgentSend.retry_api_error(
      chat_id,
      attempt,
      model,
      editor,
      schedule_action,
    )
  | DoRetryApiSend(chat_id, attempt) =>
    AgentSend.do_retry_api_send(
      chat_id,
      attempt,
      model,
      editor,
      settings,
      schedule_action,
    )
  | RetryEmptyResponse(chat_id, attempt) =>
    AgentSend.retry_empty_response(
      chat_id,
      attempt,
      model,
      editor,
      settings,
      schedule_action,
    )
  | LoadTimelineSegment(segment, node_index) =>
    // On first click into history: save current editor state for Restore Original
    let restore_editor_state =
      switch (model.restore_editor_state) {
      | None =>
        Some(Select.all(editor.editor.editor.state.zipper).selection.content)
      | Some(_) => model.restore_editor_state
      };
    let new_zipper = Zipper.unzip(~direction=Right, segment);
    let new_editor_model = Editor.Model.mk(new_zipper, ~root=Exp);
    let new_code_with_statics = CodeWithStatics.Model.mk(new_editor_model);
    (
      {
        ...model,
        restore_editor_state,
        active_timeline_node: Some(node_index),
      },
      {
        ...editor,
        editor: new_code_with_statics,
      }
      |> Updated.return,
    );
  | RestoreOriginal =>
    switch (model.restore_editor_state) {
    | Some(saved_segment) =>
      let new_zipper = Zipper.unzip(~direction=Right, saved_segment);
      let new_editor_model = Editor.Model.mk(new_zipper, ~root=Exp);
      let new_code_with_statics = CodeWithStatics.Model.mk(new_editor_model);
      (
        {
          ...model,
          restore_editor_state: None,
          active_timeline_node: None,
        },
        {
          ...editor,
          editor: new_code_with_statics,
        }
        |> Updated.return,
      );
    | None => (model, editor |> Updated.return)
    }
  | LoadSegmentIntoEditor(segment) =>
    // Replace editor with segment by converting to zipper
    let new_zipper = Zipper.unzip(~direction=Right, segment);
    let new_editor_model = Editor.Model.mk(new_zipper, ~root=Exp);
    let new_code_with_statics = CodeWithStatics.Model.mk(new_editor_model);
    (
      model,
      {
        ...editor,
        editor: new_code_with_statics,
      }
      |> Updated.return,
    );
  | SetActiveTimelineNode(node_index) => (
      {
        ...model,
        active_timeline_node: node_index,
      },
      editor |> Updated.return,
    )
  | SetToolEnabled(name, enabled) =>
    let disabled_tool_names =
      if (enabled) {
        List.filter(
          ~f=(n: string) => !String.equal(n, name),
          model.prompting.disabled_tool_names,
        );
      } else {
        List.mem(
          model.prompting.disabled_tool_names,
          name,
          ~equal=String.equal,
        )
          ? model.prompting.disabled_tool_names
          : [name, ...model.prompting.disabled_tool_names];
      };
    (
      {
        ...model,
        prompting: {
          ...model.prompting,
          disabled_tool_names,
        },
      },
      editor |> Updated.return,
    );
  | SetToolsInCategoryEnabled(category, enabled) =>
    let names_in_cat =
      CompositionUtils.Public.tools
      |> List.filter_map(~f=(tool: API.Json.t) =>
           switch (ToolUtils.get_name(tool)) {
           | Some(name)
               when String.equal(ToolUtils.category_of_tool(name), category) =>
             Some(name)
           | _ => None
           }
         );
    let disabled_tool_names =
      if (enabled) {
        List.filter(
          ~f=(n: string) => !List.mem(names_in_cat, n, ~equal=String.equal),
          model.prompting.disabled_tool_names,
        );
      } else {
        List.fold_left(
          ~f=
            (acc: list(string), n: string) =>
              List.mem(acc, n, ~equal=String.equal) ? acc : [n, ...acc],
          ~init=model.prompting.disabled_tool_names,
          names_in_cat,
        );
      };
    (
      {
        ...model,
        prompting: {
          ...model.prompting,
          disabled_tool_names,
        },
      },
      editor |> Updated.return,
    );
  | ToggleToolsViewExpanded(name) =>
    let tools_view_expanded =
      List.mem(model.tools_view_expanded, name, ~equal=String.equal)
        ? List.filter(
            ~f=(n: string) => !String.equal(n, name),
            model.tools_view_expanded,
          )
        : [name, ...model.tools_view_expanded];
    (
      {
        ...model,
        tools_view_expanded,
      },
      editor |> Updated.return,
    );
  | StreamDelta(_chat_id, flight_seq, content_delta, reasoning_delta) =>
    /* Late deltas from a stream the user Stopped or superseded are
       dropped. The same seq-gate protects HandleLLMResponse / ApiError. */
    switch (model.pending_ignore_main_reply_seq) {
    | Some(ignore_seq) when ignore_seq == flight_seq => (
        model,
        editor |> Updated.return_quiet,
      )
    | _ => (
        {
          ...model,
          pending_assistant_content:
            model.pending_assistant_content ++ content_delta,
          pending_assistant_reasoning:
            model.pending_assistant_reasoning ++ reasoning_delta,
        },
        editor |> Updated.return_quiet,
      )
    }
  };
};

let update =
    (
      action: Action.t,
      model: Model.t,
      editor: CellEditor.Model.t,
      settings: Settings.t,
      schedule_action: Action.t => unit,
    )
    : (Model.t, Updated.t(CellEditor.Model.t)) => {
  let (model, updated) =
    switch (chat_of(action)) {
    /* Answers arrive late and go to whichever slide is current, so any action
       may name a chat that is not here. */
    | Some(chat_id) when !Id.Map.mem(model.chat_system.chat_map, chat_id) => (
        release_chat(chat_id, model),
        editor |> Updated.return_quiet,
      )
    | Some(_)
    | None => update_present(action, model, editor, settings, schedule_action)
    };
  /* The conversation is not undone, so the only undo step is for an edit of
     the program. */
  let zipper = (e: CellEditor.Model.t) => e.editor.editor.state.zipper;
  (
    model,
    updated
    |> Updated.step_if_changed(
         phys_equal,
         zipper(editor),
         zipper(updated.model),
       ),
  );
};
