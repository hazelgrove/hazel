open Haz3lcore;
open Util;

/* A CodeEditor that's been restricted to only performing selection with
   mouse/keyboard, no edits to the actual code. */
// This file follows conventions in [docs/ui-architecture.md]

module Model = CodeEditable.Model;

module Update = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | Move(Action.move)
    | Select(Action.select)
    | Unselect
    | Copy
    | CopySelection(bool)
    | ContextMenu(ContextMenu.Model.action);

  let update = (~settings, action: t, model: Model.t): Updated.t(Model.t) => {
    let action': CodeEditable.Update.t =
      switch (action) {
      | Move(move) => Perform(Move(move))
      | Select(select) => Perform(Select(select))
      | Unselect => Perform(Unselect)
      | Copy => Perform(Copy)
      | CopySelection(shown) => CopySelection(shown)
      | ContextMenu(action) => ContextMenu(action)
      };
    CodeEditable.Update.update(~settings, action', model);
  };

  let convert_action: CodeEditable.Update.t => option(t) =
    fun
    // These actions are allowed in a CodeSelectable
    | Perform(Move(move)) => Some(Move(move))
    | Perform(Select(select)) => Some(Select(select))
    | Perform(Unselect) => Some(Unselect)
    | Perform(Copy) => Some(Copy)
    | CopySelection(shown) => Some(CopySelection(shown))
    | ContextMenu(action) => Some(ContextMenu(action))

    // These actions are not allowed in a CodeSelectable
    | Perform(
        Destruct(_) | Insert(_) | Put_down | Paste(_) | Reparse | Cut |
        Buffer(_) |
        Project(_) |
        Structural(_) |
        EditEntries(_) |
        Probe(_) |
        Format(_) |
        AdjustIndent(_, _) |
        ApplyCompletion(_) |
        Introduce |
        Rename(_) |
        ToggleLineComment,
      )
    | RenameField(_)
    | DebugConsole(_)
    | TAB => None;

  /* What a cell restricted to these actions takes, and so offers.
     Paste is a command of its own, whose action is only known once the
     clipboard has been read, and it edits. */
  let takes_command: ContextMenu.command => bool =
    fun
    | Perform(action) => Option.is_some(convert_action(Perform(action)))
    | RenameSymbol
    | PasteFromClipboard => false;

  let calculate = CodeEditable.Update.calculate;
};

module Selection = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = CodeEditable.Selection.t;
  let get_cursor_info = (~inject, ~selection, model) =>
    CodeEditable.Selection.get_cursor_info(
      ~inject=
        a =>
          switch (Update.convert_action(a)) {
          | Some(action) => inject(action)
          | None => Ui_effect.Ignore
          },
      ~selection,
      ~takes=Update.takes_command,
      model,
    )
    |> Cursor.map_opt(Update.convert_action);
};

module View = {
  type event = CodeEditable.View.event;

  let wrap_edit_mode =
      (edit_mode: EditMode.t(Update.t, unit))
      : EditMode.t(CodeEditable.Update.t, unit) =>
    switch (edit_mode) {
    | ReadOnly => ReadOnly
    | Editable({ inject, escape, take_focus, focus }) =>
      Editable({
        inject: a =>
          switch (Update.convert_action(a)) {
          | Some(action) => inject(action)
          | None => Ui_effect.Ignore
          },
        escape,
        take_focus,
        focus,
      })
    };

  let view = (~edit_mode) =>
    CodeEditable.View.view(
      ~edit_mode=wrap_edit_mode(edit_mode),
      ~keys_on_focus=false,
      ~shown=true,
      ~takes=Update.takes_command,
    );
};
