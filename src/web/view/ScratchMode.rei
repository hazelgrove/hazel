module Scratchpad = Slide;
module Model = SlideDeck;
module Persist = SlideStore;
module Update = SlideActions;
/* Opens the text of a share link, without writing over any scratchpad. */
let add_shared:
  (
    ~settings: Language.CoreSettings.t,
    ~name: string,
    ~text: string,
    Model.t
  ) =>
  Model.t;
let integrate_share: (~settings: Language.CoreSettings.t, Model.t) => Model.t;
module Selection: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | Cell(CellEditor.Selection.t)
    | Drv(DerivationExerciseMode.Selection.t)
    | TextBox;
  let clamp: (~selection: t, Model.t) => t;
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
  let get_derivation_info:
    (~selection: t, Model.t) => option(DrvGrading.VerifiedTree.info);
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
      ~selected: option(Selection.t),
      Model.t
    ) =>
    list(Virtual_dom.Vdom.Node.t);
  let file_menu:
    (
      ~globals: Globals.t,
      ~inject: Update.t => Virtual_dom__.Effect.t(unit),
      Model.t
    ) =>
    list(Util.WebUtil.Node.t);
  let add_drv_slide_button:
    (
      ~is_documentation: bool,
      ~inject: Update.t => Virtual_dom__.Effect.t(unit)
    ) =>
    Virtual_dom.Vdom.Node.t;
  let top_bar:
    (
      ~globals: 'a,
      ~is_documentation: bool,
      ~inject: Update.t => Virtual_dom__.Effect.t(unit),
      Model.t
    ) =>
    list(Virtual_dom.Vdom.Node.t);
};
