open Util;

module Model = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type state = History.Model.t;

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    current: state,
    future_log: list((float, History.Update.t)),
    past_log: list((float, History.Update.t)),
    replay_messages: list(string),
    replay_toggle: bool,
  };

  let equal = phys_equal;

  let load = () => {
    current: History.Model.load(),
    future_log: [],
    past_log: [],
    replay_messages: [],
    replay_toggle: false,
  };
};

module Update = {
  open Updated;

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = History.Update.t;

  // let sexp = History.Update.sexp_of_t(action);

  /* Worker replies, agent callbacks, and statics refreshes scheduled just
     before an import can arrive during Reading or Saving. Match every mode
     exhaustively so new modes or async callbacks cannot be dropped. */
  let is_deferred_reply = (action: Editors.Update.t): bool => {
    let cell_reply =
      fun
      | CellEditor.Update.ResultAction(
          UpdateResult(_) | StartStreamingEval | MergeStreamingEval(_),
        ) =>
        true
      | ResultAction(
          ToggleStepper | StepperAction(_) | EvalEditorAction(_) |
          TheoremsAction(_),
        )
      | MainEditor(_) => false;
    let drv_reply =
      fun
      | DerivationExerciseMode.Update.Editor(_, a) => cell_reply(a)
      | RefreshStatics => true
      | MapEditor(_)
      | Instructor(_)
      | Refresh => false;
    switch (action) {
    | Scratch(
        AgentAction(
          SendMessage(_) | DispatchSend(_) | HandleLLMResponse(_) |
          HandleCompactionLLMReply(_) |
          HandleChatNamingResponse(_) |
          ApiErrorResponse(_) |
          RetryApiError(_) |
          DoRetryApiSend(_) |
          RetryEmptyResponse(_) |
          FlushPendingSend(_) |
          AppendSlashCommandOutput(_) |
          StreamDelta(_),
        ),
      ) =>
      true
    | Scratch(CellAction(a)) => cell_reply(a)
    | Scratch(DrvAction(a)) => drv_reply(a)
    | Scratch(RefreshStatics) => true
    | Scratch(
        AgentAction(
          ChatSystemAction(_) | StopAgenticLoop | RequestForcedCompaction(_) |
          RunSlashCommandHelp(_) |
          RunSlashCommandCost(_) |
          RunSlashCommandShowKey(_) |
          RunSlashCommandFetchCredits(_) |
          RunSlashCommandFetchUsage(_) |
          LoadTimelineSegment(_) |
          RestoreOriginal |
          LoadSegmentIntoEditor(_) |
          SetActiveTimelineNode(_) |
          SetToolEnabled(_) |
          SetToolsInCategoryEnabled(_) |
          ToggleToolsViewExpanded(_),
        ) |
        SwitchSlide(_) |
        ResetCurrent |
        InitImportScratchpad(_) |
        FinishImportScratchpad(_) |
        Export |
        Encode |
        AddSlide |
        AddDrvSlide |
        RenameSlide |
        DeleteSlide,
      ) =>
      false
    | Configuration(CellAction(a)) => cell_reply(a)
    | Configuration(RefreshStatics) => true
    | Configuration(SwitchConfig(_) | ResetCurrent) => false
    | Tutorial(Tutorial(Editor(_, a))) => cell_reply(a)
    | Tutorial(Tutorial(RefreshStatics)) => true
    | Tutorial(
        SwitchExercise(_) |
        Tutorial(
          ResetEditor(_) | ResetTutorial | MoveToNextExercise |
          MoveToPrevExercise |
          Change_report_view,
        ) |
        ExportModule |
        ExportSubmission |
        ExportTransitionary,
      ) =>
      false
    | Exercises(Exercise(Editor(_, a))) => cell_reply(a)
    | Exercises(Exercise(RefreshStatics)) => true
    | Exercises(Exercise(ResetEditor(_) | Instructor(_))) => false
    | Exercises(Derivation(a)) => drv_reply(a)
    | Exercises(TheoremExercise(Prelude(a) | Lemmas(a) | Theorem(a))) =>
      cell_reply(a)
    | Exercises(TheoremExercise(RefreshStatics)) => true
    | Exercises(TheoremExercise(Instructor(_))) => false
    | Exercises(
        SwitchExercise(_) | ResetExercise | ExportModule | ExportSubmission |
        ExportTransitionary,
      ) =>
      false
    | SwitchMode(_)
    | ShowConfig(_) => false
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
      : Updated.t(Model.t) =>
    switch (Page.Store.phase^, action) {
    | (Reading | Saving, Globals(InitImportAll(_)))
    | (Saving, Globals(FinishImportAll(_))) =>
      Store.report(
        "An import is still being saved. Try again when it finishes.",
      );
      return_quiet(model);
    | (Idle, Globals(Log(a))) =>
      switch (a) {
      | InitImport(f) =>
        JsUtil.read_file(f, data =>
          schedule_action(Globals(Log(FinishImport(data))))
        );
        model |> Updated.return_quiet;
      | FinishImport(None) =>
        LogSidebar.log_error("Log import failed");
        model |> Updated.return_quiet;
      | FinishImport(Some(data)) =>
        switch (
          Log.read(~from_export=Export.import_just_log, data) |> Store.accept
        ) {
        | None => model |> return_quiet
        | Some(actions) =>
          let previous = model.current.current;
          let current = History.Model.reset();
          let page =
            Page.Model.keep_environment(~from=previous, current.current);
          // Retain log panel after import
          let settings = previous.globals.settings;
          let log_control =
            SidebarModel.Settings.current(
              ~mode=Editors.Model.mode_of(previous.editors),
              settings.sidebar,
            );
          /* Sidebars are per mode and the reset may change mode, so an open
             Log Control (and its replay controls) has to move with it. */
          let sidebar =
            log_control.show
            && SidebarModel.Settings.equal_panel(
                 log_control.panel,
                 LogControl,
               )
              ? SidebarModel.Settings.set_current(
                  ~mode=Editors.Model.mode_of(page.editors),
                  log_control,
                  settings.sidebar,
                )
              : settings.sidebar;
          let current = {
            ...current,
            current: {
              ...page,
              globals: {
                ...page.globals,
                settings: {
                  ...page.globals.settings,
                  show_log_panel: true,
                  sidebar,
                },
              },
            },
          };
          Model.{
            current,
            past_log: [],
            replay_toggle: false,
            future_log: actions,
            replay_messages: [
              "Imported log entries: " ++ string_of_int(List.length(actions)),
              ...model.replay_messages,
            ],
          }
          |> Updated.return_quiet;
        }
      | NextLog =>
        switch (model.future_log) {
        | [] =>
          {
            ...model,
            replay_messages: [
              "log replay finished",
              ...model.replay_messages,
            ],
            replay_toggle: false,
          }
          |> Updated.return_quiet
        | [(t, next), ...rest] =>
          print_endline("Applying next log action...");
          try({
            let updated =
              History.Update.update(
                ~import_log,
                ~get_log_and,
                ~schedule_action,
                next,
                model.current,
              );
            {
              ...updated,
              model: {
                current: updated.model,
                future_log: rest,
                past_log: [(t, next), ...model.past_log],
                replay_messages: model.replay_messages,
                replay_toggle: model.replay_toggle,
              },
            };
          }) {
          | _ =>
            LogSidebar.log_error("Failed to apply log action");
            Model.{
              ...model,
              replay_messages: [
                "Error applying log action : " ++ History.Update.show(next),
                ...model.replay_messages,
              ],
              future_log: model.future_log,
              replay_toggle: false,
            }
            |> return_quiet;
          };
        }
      | SkipLog =>
        switch (model.future_log) {
        | [] =>
          {
            ...model,
            replay_messages: [
              "No log entry to skip",
              ...model.replay_messages,
            ],
          }
          |> return_quiet
        | [(_, _), ...rest] =>
          {
            ...model,
            replay_messages: [
              "Skipped a log entry",
              ...model.replay_messages,
            ],
            future_log: rest,
          }
          |> return_quiet
        }
      | ToggleReplay =>
        Model.{
          ...model,
          replay_toggle: !model.replay_toggle,
        }
        |> return_quiet
      | ClearLog =>
        Log.DB.clear_and(() => ());
        {
          ...model,
          future_log: [],
          past_log: [],
          replay_messages: [
            "Cleared all log entries",
            ...model.replay_messages,
          ],
        }
        |> return_quiet;
      }
    /* The file has not changed storage while the reader is running.
       Let a pending save finish even if the reader later fails. */
    | (
        Reading | Saving,
        Globals(SetFontMetrics(_) | SetMetaDown(_)) as action,
      )
    | (Reading, Save as action)
    | (Reading, Globals(FinishImportAll(_)) as action)
    | (Saving, ImportFinished(_) as action)
    | (Idle, action) =>
      let current =
        History.Update.update(
          ~import_log,
          ~get_log_and,
          ~schedule_action,
          action,
          model.current,
        );
      let _ = Log.update(action, current);
      {
        ...current,
        model: {
          current: current.model,
          future_log: model.future_log,
          past_log: model.past_log,
          replay_toggle: model.replay_toggle,
          replay_messages: model.replay_messages,
        },
      };
    /* A reply scheduled just before import can arrive during it. Wait
       with the replies scheduled during import for the same page. */
    | (Reading | Saving, Editors(reply)) when is_deferred_reply(reply) =>
      Page.Update.schedule_reply(schedule_action, action);
      return_quiet(model);
    | (Reading | Saving, Globals(SetAgentGlobals(SetAvailableLLMs(_)))) =>
      Page.Update.schedule_reply(schedule_action, action);
      return_quiet(model);
    /* Pause all other actions until we know which page survives; replies
       and changes to the live environment are handled above. */
    | (
        Reading | Saving,
        Globals(_) | Editors(_) | ExplainThis(_) | MakeActive(_) | Benchmark(_) |
        ImportFinished(_) |
        Refresh |
        Start |
        Save,
      ) =>
      return_quiet(model)
    };

  let calculate =
      (
        ~schedule_action: t => unit,
        ~is_edited: bool,
        ~dynamics,
        model: Model.t,
      )
      : Model.t => {
    current:
      model.current
      |> History.Update.calculate(~schedule_action, ~is_edited, ~dynamics),
    future_log: model.future_log,
    past_log: model.past_log,
    replay_messages: model.replay_messages,
    replay_toggle: model.replay_toggle,
  };
};

module View = {
  let view =
      (~get_log_and, ~inject: Update.t => Ui_effect.t(unit), model: Model.t) => {
    History.View.view(
      ~log_model=
        LogSidebar.Model.{
          messages: model.replay_messages,
          is_playing: model.replay_toggle,
          current_step: List.length(model.past_log),
          total_steps:
            List.length(model.past_log) + List.length(model.future_log),
          show_details: true,
        },
      ~get_log_and,
      ~inject,
      model.current,
    );
  };
};
