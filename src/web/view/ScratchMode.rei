module Model = SlideDeck;
module Update = SlideActions;

module Selection: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | Cell(CellEditor.Selection.t)
    | Drv(DerivationExerciseMode.Selection.t)
    | TextBox;
  /* Keep a derivation selection within the selected slide. */
  let clamp: (~selection: t, Model.t) => t;
  /* Offer the active editor’s commands and the slide shortcuts. */
  let get_cursor_info:
    (
      ~settings: Settings.t,
      ~inject: Update.t => Ui_effect.t(unit),
      ~selection: t,
      Model.t
    ) =>
    Cursor.cursor(Update.t);
  /* Locate a tile in the selected slide and return its action and selection. */
  let jump_to_tile:
    (~settings: Settings.t, Util.Id.t, Model.t) => option((Update.t, t));
  /* Return grading information for a selected derivation, if any. */
  let get_derivation_info:
    (~selection: t, Model.t) => option(DrvGrading.VerifiedTree.info);
};
module View: {
  type event =
    | MakeActive(Selection.t);
  /* Render the selected slide and route its events to the page. */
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
  /* Build the file and reset commands for this mode. */
  let file_menu:
    (
      ~globals: Globals.t,
      ~inject: Update.t => Virtual_dom__.Effect.t(unit),
      Model.t
    ) =>
    list(Util.WebUtil.Node.t);
  /* Show the slide path and the controls for managing slides. */
  let top_bar:
    (
      ~globals: 'a,
      ~is_documentation: bool,
      ~inject: Update.t => Virtual_dom__.Effect.t(unit),
      Model.t
    ) =>
    list(Virtual_dom.Vdom.Node.t);
};
