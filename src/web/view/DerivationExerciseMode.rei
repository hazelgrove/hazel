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
      DerivationExercise.p(Haz3lcore.Zipper.t)
    ) =>
    t;
  let is_editable:
    (
      ~instructor_mode: bool,
      ~scratch_mode: bool=?,
      ~trees: list('a),
      DerivationExercise.pos
    ) =>
    bool;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type persistent = DerivationExercise.persistent_state;
  let persist: t => persistent;
  /* What a student's export holds: nothing only an instructor can edit. */
  let students_part:
    (persistent, ~spec: DerivationExercise.spec) => persistent;
  let unpersist:
    (
      ~settings: 'a,
      ~instructor_mode: bool,
      persistent,
      DerivationExercise.spec
    ) =>
    t;
  let get_derivation_info_at:
    (DerivationExercise.pos, t) => option(DrvGrading.VerifiedTree.info);
  let get_problem_editors:
    (~scratch_mode: bool, t) =>
    list((option(string), list(CodeEditable.Model.t)));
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
  /* These actions go into the submission log. Store each operation and its
     arguments so replay can apply it to the tree at that step. */
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type tree_edit =
    | AddPremise(DerivationExercise.pos, int)
    | DeletePremise(DerivationExercise.pos)
    | PopPremise(DerivationExercise.pos)
    | PushPremise(DerivationExercise.pos)
    | AddAbbr(int)
    | SwitchAbbr(DerivationExercise.pos, int)
    | SwitchRule(DerivationExercise.pos, option(Language.RuleImage.t))
    | SetRuleSet(Language.RuleImage.rule_set);

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | Editor(DerivationExercise.pos, CellEditor.Update.t)
    | MapEditor(tree_edit)
    | Instructor(instructor)
    | Refresh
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
  let current_hover_rule: ref(Language.Rule.t);
  let ( let* ):
    (Js_of_ocaml.Js.Opt.t('a), 'a => Js_of_ocaml.Js.t(bool)) =>
    Js_of_ocaml.Js.t(bool);
  let loop: (~max_tries: int=?, unit => bool, float) => unit;
  let selector: string;
  let selector_origin: string;
  let selector_copied: string;
  let opt_get_origin:
    unit =>
    Js_of_ocaml__.Js.opt(Js_of_ocaml__.Js.t(Js_of_ocaml.Dom_html.element));
  let opt_get_copied:
    unit =>
    Js_of_ocaml__.Js.opt(Js_of_ocaml__.Js.t(Js_of_ocaml.Dom_html.element));
  let try_remove_copied: 'a => Js_of_ocaml.Js.t(bool);
  let elem: Core.Lazy.t(Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element));
  let shadow_root:
    Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element) =>
    option(Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element));
  module Open:
    (
       {
        let rule_set: Language.RuleImage.rule_set;
        let pos: DerivationExercise.pos;
        let schedule_action: Update.t => Ui_effect.t(unit);
      },
    ) =>
     {
      let copy_hover_rule_spec:
        (
          Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element),
          Js_of_ocaml.Js.t({
            ..
            clientX:
              Js_of_ocaml.Js.gen_prop({.. get: Js_of_ocaml.Js.number_t }),
            clientY:
              Js_of_ocaml.Js.gen_prop({.. get: Js_of_ocaml.Js.number_t }),
          })
        ) =>
        Js_of_ocaml.Js.t(bool);
      let bind_event_handler:
        Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element) => unit;
      let bind_event_handler_all: unit => bool;
      let bind_event_handler_search: unit => unit;
      let from_rule:
        Language.RuleImage.t =>
        Js_of_ocaml.Js.t({
          .
          handler: Js_of_ocaml.Js.readonly_prop(unit => unit),
          id: Js_of_ocaml.Js.readonly_prop(string),
          keywords: Js_of_ocaml.Js.readonly_prop(string),
          section:
            Js_of_ocaml.Js.readonly_prop(Js_of_ocaml.Js.optdef(string)),
          title: Js_of_ocaml.Js.readonly_prop(string),
        });
      let set_data: unit => unit;
    };
  let open_command_palette:
    (
      ~rule_set: Language.RuleImage.rule_set,
      ~pos: DerivationExercise.pos,
      ~inject: Update.t => Ui_effect.t(unit)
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
