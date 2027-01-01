module Model: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type editing_flags = {
    editing_title: bool,
    editing_module_name: bool,
    editing_prompt: bool,
  };
  let editing_flags_false: editing_flags;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    spec: DerivationExercise.spec,
    editors: DerivationExercise.p(Haz3lcore.Editor.t),
    cells: DerivationExercise.stitched(CellEditor.Model.t),
    verified_tree: DrvGrading.VerifiedTree.t,
    pos: DerivationExercise.pos,
    editing_flags,
  };
  let of_spec:
    (
      ~settings: 'a,
      ~instructor_mode: bool,
      ~scratch_mode: bool=?,
      DerivationExercise.p(Haz3lcore.Zipper.t)
    ) =>
    t;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type persistent = DerivationExercise.persistent_state;
  /* `persist` and `unpersist` are for slides, the other two for exercises. */
  let persist: t => persistent;
  let unpersist:
    (
      ~settings: 'a,
      ~instructor_mode: bool,
      persistent,
      DerivationExercise.spec
    ) =>
    t;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type persistent_exercise = DerivationExercise.Saved.t;
  let persist_exercise: t => persistent_exercise;
  let unpersist_exercise:
    (
      ~settings: 'a,
      ~instructor_mode: bool,
      persistent_exercise,
      DerivationExercise.spec
    ) =>
    t;
  let get_derivation_info_at:
    (DerivationExercise.pos, t) => option(DrvGrading.VerifiedTree.info);
  let get_problem_editors:
    (~scratch_mode: bool, t) =>
    list((option(string), list(CellEditor.Model.t)));
  let map_editors:
    (
      ~editor: Haz3lcore.Editor.t => Haz3lcore.Editor.t,
      ~cell: CellEditor.Model.t => CellEditor.Model.t,
      t
    ) =>
    t;
};
let verified_tree:
  (
    DerivationExercise.p(Haz3lcore.Editor.t),
    DerivationExercise.stitched(CellEditor.Model.t)
  ) =>
  DrvGrading.VerifiedTree.t;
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
    | Editor(DerivationExercise.pos, CellEditor.Update.t)
    | MapEditor(DerivationExercise.eds => DerivationExercise.eds)
    | Instructor(instructor)
    | RefreshStatics;
  let instructor_update:
    (~settings: Settings.t, instructor, Model.t) => Updated.t(Model.t);
  let update:
    (
      ~settings: Settings.t,
      ~schedule_action: 'a,
      ~scratch_mode: bool=?,
      t,
      Model.t
    ) =>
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
    | TextBox
    | InCell(DerivationExercise.pos, CellEditor.Selection.t);
  let pos_of: t => option(DerivationExercise.pos);
  /** `selection`, moved to a cell of `Model.t` if it names none. */
  let clamp: (~selection: t, Model.t) => t;
  let get_cursor_info:
    (~inject: Update.t => Ui_effect.t(unit), ~selection: t, Model.t) =>
    Cursor.cursor(Update.t);
  let jump_to_tile:
    (~settings: Settings.t, Language.Id.t, Model.t) => option((Update.t, t));
  let get_derivation_info:
    (~selection: t, Model.t) => option(DrvGrading.VerifiedTree.info);
};
module NinjaKeys: {
  let focus_search: unit => unit;
  let active_rule: unit => option(Language.Rule.t);
  let open_command_palette:
    (
      ~rule_set: Language.RuleImage.rule_set,
      ~pos: DerivationExercise.pos,
      ~inject: Update.t => Ui_effect.t(unit),
      ~inject_global: Globals.Action.t => Ui_effect.t(unit)
    ) =>
    unit;
};
module FakeCode: {
  let token_wrapper: (string, string) => Virtual_dom.Vdom.Node.t;
  let span_exp: string => Virtual_dom.Vdom.Node.t;
  let span_var: string => Virtual_dom.Vdom.Node.t;
  let span_pat: string => Virtual_dom.Vdom.Node.t;
  let span_secondary: string => Virtual_dom.Vdom.Node.t;
  let span_explicit_hole: string => Virtual_dom.Vdom.Node.t;
  let code_wrapper: list(Virtual_dom.Vdom.Node.t) => Virtual_dom.Vdom.Node.t;
};
module View: {
  type view_info = (DerivationExercise.pos, DrvGrading.VerifiedTree.info, ed)
  and ed =
    | Just(option(Language.RuleImage.t), CellEditor.Model.t)
    | Abbr(option(int));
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
      ~scratch_mode: bool=?,
      Model.t
    ) =>
    list(Virtual_dom.Vdom.Node.t);
};
