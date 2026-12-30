module Model: {
  module UI: {
    [@deriving (show({ with_path: false }), sexp, yojson)]
    type active_view =
      | Chat
      | Todos;
    [@deriving (show({ with_path: false }), sexp, yojson)]
    type subtask_ui = {expanded: bool};
    [@deriving (show({ with_path: false }), sexp, yojson)]
    type task_ui = {expanded: bool};
    [@deriving (show({ with_path: false }), sexp, yojson)]
    type t = {
      active_view,
      display_task: option(string),
      show_archive: bool,
    };
  };
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type completion_status =
    | Completed
    | Failed;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type completion_info = {
    summary: string,
    elapsed_time: float,
    status: completion_status,
  };
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type metadata = {
    began_at: float,
    completed_at: option(float),
    last_updated_at: float,
  };
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type subtask = {
    title: string,
    description: string,
    tools_used: list(AgentToolResult.tool_result),
    completion_info: option(completion_info),
    subtask_ui: UI.subtask_ui,
    metadata,
  };
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type task = {
    title: string,
    description: string,
    subtasks: Util.Maps.StringMap.t(subtask),
    subtask_ordering: list(string),
    completion_info: option(completion_info),
    active_subtask: option(string),
    task_ui: UI.task_ui,
    metadata,
  };
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type task_dict = Util.Maps.StringMap.t(task);
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    active_task: option(string),
    task_dict,
    t_ui: UI.t,
  };
};
module Utils: {
  module SubtaskUtils: {
    let is_completed: Model.subtask => bool;
    let is_failed: Model.subtask => bool;
    let find_subtask: (Model.task, string) => option(Model.subtask);
    let is_active: (Model.task, string) => bool;
    let subtask_to_pretty_string: (Model.task, Model.subtask) => string;
    let mk: (~title: string, ~description: string) => Model.subtask;
    let json_to_subtask: Util.API.Json.t => Model.subtask;
  };
  module TaskUtils: {
    [@deriving (show({ with_path: false }), sexp, yojson)]
    type task = Model.task;
    let ordered_subtasks_of: task => list(Model.subtask);
    let get_incompleted_subtasks: task => list(Model.subtask);
    let get_next_incomplete_subtask_title: task => option(string);
    let find_task: (Model.t, string) => option(task);
    let is_active: (Model.t, string) => bool;
    let task_to_pretty_string: (Model.t, task) => string;
    let set_first_subtask_as_active: task => task;
    let active_subtask: task => option(Model.subtask);
    let write_subtask: (~task: task, ~subtask: Model.subtask) => task;
    let mk:
      (
        ~title: string,
        ~description: string,
        ~subtasks: list(Model.subtask)
      ) =>
      task;
    let json_to_task: Util.API.Json.t => task;
  };
  module TaskDictUtils: {
    let sorted_task_dict: Model.task_dict => list(TaskUtils.task);
  };
  module MainUtils: {
    let active_task: Model.t => option(TaskUtils.task);
    let displayed_task: Model.t => option(TaskUtils.task);
    let active_task_to_pretty_string: Model.t => string;
    let init: unit => Model.t;
    module SafeTaskAssertion: {
      let assert_no_duplicates_in_ordering: (~task: TaskUtils.task) => unit;
      let assert_all_subtasks_from_ordering_exist_in_map:
        (~task: TaskUtils.task) => unit;
      let assert_all_subtasks_from_map_referenced_in_ordering:
        (~task: TaskUtils.task) => unit;
    };
    [@deriving (show({ with_path: false }), sexp, yojson)]
    type task_write_result =
      | Success(Model.t)
      | Failure(string);
    let write_task:
      (~model: Model.t, ~task: TaskUtils.task) => task_write_result;
  };
};
module Update: {
  module Action: {
    module UIAction: {
      [@deriving (show({ with_path: false }), sexp, yojson)]
      type action =
        | SwitchView(Model.UI.active_view)
        | ToggleShowTaskDictionary
        | SetDisplayTask(string)
        | ExpandSubtask(string)
        | SetToolResultExpanded(string, int, bool)
        | AddToolResultToActiveSubtask(AgentToolResult.tool_result);
    };
    module BackendAction: {
      [@deriving (show({ with_path: false }), sexp, yojson)]
      type action =
        | CreateNewTask(Model.task)
        | UnsetActiveTask
        | SetActiveTask(string)
        | UnsetActiveSubtask
        | SetActiveSubtask(string)
        | MarkActiveTaskComplete(string)
        | MarkActiveTaskIncomplete
        | MarkActiveSubtaskComplete(string)
        | MarkActiveSubtaskIncomplete
        | MarkActiveSubtaskFailed(string)
        | MarkActiveTaskFailed(string)
        | AddNewSubtaskToActiveTask(Model.subtask)
        | ReorderSubtasksInActiveTask(list(string))
        | UpdateActiveTask(option(string), option(string))
        | UpdateActiveSubtask(option(string), option(string))
        | DeleteTask(string)
        | DeleteSubtask(string);
    };
    [@deriving (show({ with_path: false }), sexp, yojson)]
    type action =
      | UIAction(UIAction.action)
      | BackendAction(BackendAction.action);
    [@deriving (show({ with_path: false }), sexp, yojson)]
    type result =
      | Success(Model.t)
      | Failure(string);
  };
  module UpdateUtils: {
    let write_task: (~model: Model.t, ~task: Model.task) => Action.result;
    let set_active_subtask_dispatch:
      (~model: Model.t, ~subtask_name: option(string)) => Action.result;
  };
  let update: (~model: Model.t, ~action: Action.action) => Action.result;
};
