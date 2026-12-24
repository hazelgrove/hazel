module Model: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type editing_flags = {
    editing_title: bool,
    editing_prompt: bool,
    editing_test_val_rep: bool,
    editing_mut_test_rep: bool,
    editing_impl_grd_rep: bool,
    editing_module_name: bool,
    editing_syntax_rep: bool,
  };
  let editing_flags_false: editing_flags;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    spec: CodeExercise.spec,
    editors: CodeExercise.p(Haz3lcore.Editor.t),
    cells: CodeExercise.stitched(CellEditor.Model.t),
    editing_flags,
  };
  let of_spec:
    (
      ~settings: 'a,
      ~instructor_mode: bool,
      CodeExercise.p(Haz3lcore.Zipper.t)
    ) =>
    t;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type persistent = CodeExercise.persistent_state;
  let persist: (t, ~instructor_mode: bool) => CodeExercise.persistent_state;
  let unpersist:
    (
      ~instructor_mode: bool,
      CodeExercise.spec,
      CodeExercise.persistent_state
    ) =>
    t;
  let get_problem_editors:
    (~instructor_mode: bool, t) =>
    list((option(string), list(CodeEditable.Model.t)));
};
module Update: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type instructor =
    | EditingTitle
    | EditingPrompt
    | EditingTestValRep
    | EditingMutTestRep
    | EditingImplGrdRep
    | EditingModuleName
    | EditingSyntaxRep
    | UpdateTitle(string)
    | AddBuggyImplementation
    | DeleteBuggyImplementation(int)
    | UpdatePrompt(string)
    | UpdateTestValRep(int, int)
    | UpdateMutTestRep(int, list(string))
    | UpdateImplGrdRep(int, list(string))
    | UpdateSyntaxRep(list(string))
    | UpdateModuleName(string);
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | Editor(CodeExercise.pos, CellEditor.Update.t)
    | RefreshStatics
    | ResetEditor(CodeExercise.pos)
    | Instructor(instructor);
  /* What a student's or instructor's cell at this position takes. */
  let cell_mode:
    (~instructor_mode: bool, CodeExercise.pos) => CellEditor.Update.mode;
  let instructor_update:
    (~settings: Settings.t, instructor, Model.t) => Updated.t(Model.t);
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
    | Cell(CodeExercise.pos, CellEditor.Selection.t)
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
  let view:
    (
      ~globals: Globals.t,
      ~signal: event => Virtual_dom__.Effect.t(unit),
      ~inject: Update.t => Virtual_dom__.Effect.t(unit),
      ~inject_explainthis:
        ExplainThisUpdate.update => Virtual_dom__.Effect.t(unit),
      ~selection: option(Selection.t),
      Model.t
    ) =>
    list(Virtual_dom.Vdom.Node.t);
};
