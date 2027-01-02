[@deriving (show({ with_path: false }), sexp, yojson)]
type t =
  | ChatSystemAction(ChatSystem.Update.Action.t)
  | SendMessage(Message.Model.t, Haz3lcore.Id.t)
  | DispatchSend(Haz3lcore.Id.t, int)
  | HandleLLMResponse(Util.OpenRouter.Reply.Model.t, Haz3lcore.Id.t, int, int)
  | HandleCompactionLLMReply(
      Util.OpenRouter.Reply.Model.t,
      Haz3lcore.Id.t,
      int,
    )
  | HandleChatNamingResponse(string, Haz3lcore.Id.t)
  | ApiErrorResponse(
      Haz3lcore.Id.t,
      Message.Model.t,
      AgentModel.llm_error_origin,
    )
  | RetryApiError(Haz3lcore.Id.t, int, int)
  | DoRetryApiSend(Haz3lcore.Id.t, int, int)
  | RetryEmptyResponse(Haz3lcore.Id.t, int, int)
  | LoadTimelineSegment(Haz3lcore.Segment.t, int)
  | RestoreOriginal
  | LoadSegmentIntoEditor(Haz3lcore.Segment.t)
  | SetActiveTimelineNode(option(int))
  | SetToolEnabled(string, bool)
  | SetToolsInCategoryEnabled(string, bool)
  | ToggleToolsViewExpanded(string)
  | RequestForcedCompaction(Haz3lcore.Id.t)
  | StopAgenticLoop
  | FlushPendingSend(Haz3lcore.Id.t)
  | RunSlashCommandCost(Haz3lcore.Id.t)
  | RunSlashCommandHelp(Haz3lcore.Id.t)
  | RunSlashCommandShowKey(Haz3lcore.Id.t)
  | RunSlashCommandFetchCredits(Haz3lcore.Id.t)
  | RunSlashCommandFetchUsage(Haz3lcore.Id.t)
  | AppendSlashCommandOutput(
      Haz3lcore.Id.t,
      Message.Model.slash_command_payload,
    )
  | StreamDelta(Haz3lcore.Id.t, int, string, string);

/** The stream or deferred request completed by taking this action. */
let completed_flight: t => option(int);
