open Haz3lcore;
open Language;
type cursor('update) = {
  info: option(Info.t),
  /* What the bottom inspector describes when there is no implied hole. */
  inspected: option(Info.t),
  /* What the inspected label names, if it is one. */
  named_by_label: option(Info.named),
  /* Used only by the bottom inspector; ordinary indication still supplies
     context, navigation, explanations, and sidebars. Lazy when quiver is off. */
  implied_hole: Lazy.t(option(Info.t)),
  selected_text: option(unit => string),
  selection: option(Segment.t),
  indicated_piece: option(Piece.t),
  editor: option(Editor.t),
  editor_read_only: bool,
  editor_action: Action.t => option('update),
  undo_action: option('update),
  redo_action: option('update),
  /* Global statics summary for status indicator */
  error_ids: list(Util.Id.t),
  /* Context-sensitive actions for command palette and keyboard shortcuts */
  contextual_actions: list(ContextualAction.t),
};

let map = (f: 'a => 'b, cursor) => {
  ...cursor,
  editor_action: x => x |> cursor.editor_action |> Option.map(~f),
  undo_action: cursor.undo_action |> Option.map(~f),
  redo_action: cursor.redo_action |> Option.map(~f),
  contextual_actions: cursor.contextual_actions,
};

let map_opt = (f: 'a => option('b), cursor) => {
  ...cursor,
  editor_action: x => x |> cursor.editor_action |> Option.bind(_, ~f),
  undo_action: cursor.undo_action |> Option.bind(_, ~f),
  redo_action: cursor.redo_action |> Option.bind(_, ~f),
  contextual_actions: cursor.contextual_actions,
};

let empty = {
  info: None,
  inspected: None,
  named_by_label: None,
  implied_hole: Lazy.from_val(None),
  selected_text: None,
  selection: None,
  indicated_piece: None,
  editor: None,
  editor_read_only: false,
  editor_action: _ => None,
  undo_action: None,
  redo_action: None,
  error_ids: [],
  contextual_actions: [],
};

let indicated_id = (cursor: cursor(_)): option(Id.t) =>
  Option.map(~f=Piece.id, cursor.indicated_piece);

/* What Explain This explains: at a projection's label, the projection */
let explained = (cursor: cursor(_)): option(Info.t) =>
  switch (cursor.named_by_label) {
  | Some(Projection(info)) => Some(info)
  | Some(EntryValue(_))
  | None => cursor.info
  };

let with_actions = (actions: list(ContextualAction.t), cursor) => {
  ...cursor,
  contextual_actions: cursor.contextual_actions @ actions,
};

let (let+) = (cursor, f) => map(f, cursor);
