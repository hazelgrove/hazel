module Model: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    spec: Tutorial.spec,
    editors: Tutorial.p(Haz3lcore.Editor.t),
    cells: Tutorial.stitched(CellEditor.Model.t),
  };
  let of_spec:
    (~settings: 'a, ~instructor_mode: bool, Tutorial.p(Haz3lcore.Zipper.t)) =>
    t;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type persistent = Tutorial.persistent_tutorial_mode;
  let persist:
    (t, ~instructor_mode: bool) =>
    list((Tutorial.pos, Haz3lcore.PersistentZipper.t));
  let unpersist:
    (
      ~instructor_mode: bool,
      Core.List.Assoc.t(Tutorial.pos, Haz3lcore.PersistentZipper.t),
      Tutorial.spec,
      ~settings: 'a
    ) =>
    t;
  let all_tests_passed: t => bool;
  let return_title: t => string;
};
module Update: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | Editor(Tutorial.pos, CellEditor.Update.t)
    | RefreshStatics
    | ResetEditor(Tutorial.pos)
    | ResetTutorial
    | MoveToNextExercise
    | MoveToPrevExercise
    | Change_report_view;
  /* What a student's or instructor's cell at this position takes. */
  let cell_mode:
    (~instructor_mode: bool, Tutorial.pos) => CellEditor.Update.mode;
  let update:
    (~settings: Settings.t, ~schedule_action: 'a, t, Model.t) =>
    Updated.t(Model.t);
  let calculate:
    (
      ~settings: Language.CoreSettings.t,
      ~autoprobe_mode: Haz3lcore.AutoProbe.t,
      ~is_edited: bool,
      ~schedule_action: t => unit,
      Model.t
    ) =>
    Model.t;
};
module Selection: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | Cell(Tutorial.pos, CellEditor.Selection.t)
    | TextBox;
  let get_cursor_info:
    (
      ~settings: Settings.t,
      ~inject: Update.t => Ui_effect.t(unit),
      ~selection: t,
      Model.t
    ) =>
    Cursor.cursor(Update.t);
  let jump_to_tile:
    (~settings: Settings.t, Util.Id.t, Model.t) => option((Update.t, t));
};
module View: {
  type event =
    | MakeActive(Selection.t);
  type vis_marked('a) =
    | InstructorOnly(unit => 'a)
    | Always('a);
  let render_cells:
    (Settings.t, list(vis_marked(Virtual_dom.Vdom.Node.t))) =>
    list(Virtual_dom.Vdom.Node.t);
  let no_editor_marker: string;
  let video_open: string;
  let video_close: string;
  let has_marker: (string, string) => bool;
  let remove_all: (string, string) => string;
  type prompt_seg =
    | Text(string)
    | Video(string);
  let split_video: string => list(prompt_seg);
  let video_node: string => Virtual_dom.Vdom.Node.t;
  let is_tasks_header: string => bool;
  let split_tasks: string => (string, option(string));
  let view:
    (
      ~globals: Globals.t,
      ~signal: event => Virtual_dom__.Effect.t(unit),
      ~inject: Update.t => Virtual_dom__.Effect.t(unit),
      ~inject_explainthis:
        ExplainThisUpdate.update => Virtual_dom__.Effect.t(unit),
      ~selection: option(Selection.t),
      ~is_first: bool,
      ~is_last: bool,
      Model.t
    ) =>
    list(Virtual_dom.Vdom.Node.t);
};
