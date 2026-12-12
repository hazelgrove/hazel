open Haz3lcore;
open Util;

/* A CodeEditor that's been restricted to only performing selection with
   mouse/keyboard, no edits to the actual code. */
// This file follows conventions in [docs/ui-architecture.md]

module Model = CodeEditable.Model;

module Update = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t =
    | Move(Action.move)
    | Select(Action.select)
    | Unselect(option(Util.Direction.t))
    | Copy
    /* A click on a folded result value (see ResultDisplay). The code
       itself doesn't change: the result view that owns it re-renders. */
    | UnfoldClosure(list(string));

  let update = (~settings, action: t, model: Model.t): Updated.t(Model.t) => {
    let perform = (a: Action.t) =>
      CodeEditable.Update.update(~settings, Perform(a), model);
    switch (action) {
    | Move(move) => perform(Move(move))
    | Select(select) => perform(Select(select))
    | Unselect(dir) => perform(Unselect(dir))
    | Copy => perform(Copy)
    | UnfoldClosure(_) => Updated.return_quiet(model)
    };
  };

  let convert_action: CodeEditable.Update.t => option(t) =
    fun
    // These actions are allowed in a CodeSelectable
    | Perform(Move(move)) => Some(Move(move))
    | Perform(Select(select)) => Some(Select(select))
    | Perform(Unselect(dir)) => Some(Unselect(dir))
    | Perform(Copy) => Some(Copy)
    | Perform(Project(UnfoldClosure(path))) => Some(UnfoldClosure(path))

    // These actions are not allowed in a CodeSelectable
    | Perform(
        Destruct(_) | Insert(_) | Put_down | Paste(_) | Reparse | Cut |
        Buffer(_) |
        Project(
          SampleFocus(_) | SetIndicated(_) | RemoveIndicated | SetSyntax(_) |
          SetModel(_) |
          Focus(_) |
          Escape(_) |
          EscapeToLineEnd(_),
        ) |
        Structural(_) |
        Probe(_) |
        Format(_) |
        AdjustIndent(_, _) |
        ApplyCompletion(_) |
        Introduce |
        ToggleLineComment,
      )
    | DebugConsole(_)
    | ContextMenu(_)
    | TAB => None;

  let calculate = CodeEditable.Update.calculate;
};

module Selection = {
  [@deriving (show({with_path: false}), sexp, yojson)]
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
      model,
    )
    |> (
      ci =>
        Cursor.{
          ...ci,
          editor_read_only: true,
        }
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
    | Editable({inject, escape, take_focus, focus}) =>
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
    CodeEditable.View.view(~edit_mode=wrap_edit_mode(edit_mode));
};
