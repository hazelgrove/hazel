module Model: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type cells = {
    prelude: CellEditor.Model.t,
    lemmas: CellEditor.Model.t,
    theorem: CellEditor.Model.t,
  };
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type editing_flags = {
    editing_title: bool,
    editing_module_name: bool,
    editing_prompt: bool,
  };
  let editing_flags_false: editing_flags;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    title: string,
    module_name: string,
    prompt: string,
    spec: TheoremExercise.spec,
    cells,
    editing_flags,
  };
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type persistent = {
    [@sexp.option]
    title: option(string),
    [@sexp.option]
    module_name: option(string),
    [@sexp.option]
    prompt: option(string),
    [@sexp.option]
    prelude: option(Haz3lcore.PersistentZipper.t),
    [@sexp.option]
    statement: option(Haz3lcore.PersistentZipper.t),
    [@sexp.option]
    lemmas: option(Haz3lcore.PersistentZipper.t),
    lemmas_result: EvalResult.Model.persistent,
    theorem: EvalResult.Model.persistent,
  };
  let persist: t => persistent;
  let students_part: persistent => persistent;
  let unpersist: (TheoremExercise.spec, persistent) => t;
  let of_spec: TheoremExercise.spec => t;
  let spec_of_t: t => TheoremExercise.spec;
  let export_module: t => string;
  let get_problem_editors:
    t => list((option(string), list(CodeEditable.Model.t)));
  /* That the lemmas change what the goal means (Redefinitions.message) */
  let redefinitions: t => option(list(Redefinitions.part));
};
/* The programs for the lemmas cell and the instructor's goal. */
let stitch:
  (
    ~prelude: Language.Exp.t,
    ~lemmas: Language.Exp.t,
    ~theorem: Language.Exp.t
  ) =>
  (Language.Exp.t, Language.Exp.t);

module Update: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type instructor =
    | EditingTitle
    | EditingModuleName
    | EditingPrompt
    | UpdateTitle(string)
    | UpdateModuleName(string)
    | UpdatePrompt(string);
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | Instructor(instructor)
    | Prelude(CellEditor.Update.t)
    | Lemmas(CellEditor.Update.t)
    | Theorem(CellEditor.Update.t)
    | RefreshStatics;
  let instructor_update:
    (~settings: Settings.t, instructor, Model.t) => Updated.t(Model.t);
  /* What the prelude and theorem cells take. */
  let prelude_mode: (~instructor_mode: bool) => CellEditor.Update.mode;
  let theorem_mode: (~instructor_mode: bool) => CellEditor.Update.mode;
  let without_rejected_steps: (~instructor_mode: bool, Model.t) => Model.t;
  let update: (~settings: Settings.t, t, Model.t) => Updated.t(Model.t);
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
    | TextBox
    | Prelude(CellEditor.Selection.t)
    | Lemmas(CellEditor.Selection.t)
    | Theorem(CellEditor.Selection.t);
  let get_cursor_info:
    (
      ~settings: Settings.t,
      ~inject: Update.t => Ui_effect.t(unit),
      ~selection: t,
      Model.t
    ) =>
    Cursor.cursor(Update.t);
  let jump_to_tile: (Util.Id.t, Model.t) => option((Update.t, t));
};
module View: {
  let view:
    (
      ~globals: Globals.t,
      ~take_focus: Selection.t => Ui_effect.t(unit),
      ~inject: Update.t => Ui_effect.t(unit),
      ~inject_explainthis: ExplainThisUpdate.update => Ui_effect.t(unit),
      ~selection: option(Selection.t),
      Model.t
    ) =>
    list(Virtual_dom.Vdom.Node.t);
};
