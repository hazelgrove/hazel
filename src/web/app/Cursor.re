open Haz3lcore;
open Language;
/* What is known of the term at the cursor. A term a user wrote has statics'
   info; an evaluated term, in an editor showing a result or a step, has its
   type from InternalTyping. */
type term_info =
  | Written(Info.t)
  | Internal(InternalTyping.info);

type cursor('update) = {
  info: option(term_info),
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

let with_actions = (actions: list(ContextualAction.t), cursor) => {
  ...cursor,
  contextual_actions: cursor.contextual_actions @ actions,
};

let (let+) = (cursor, f) => map(f, cursor);

/* The info at the cursor of an editor showing an evaluated term, from its
   type assignment */
let internal_info =
    (typing: InternalTyping.t, z: Zipper.t): option(term_info) =>
  Indicated.for_decoration(z)
  |> Option.bind(~f=({piece, _}: Indicated.piece) =>
       Id.Map.find_opt(Piece.id(piece), typing)
     )
  |> Option.map(~f=info => Internal(info));

/* Statics' info at the cursor: none for an evaluated term */
let written_info = (cursor: cursor('update)): option(Info.t) =>
  switch (cursor.info) {
  | Some(Written(info)) => Some(info)
  | Some(Internal(_))
  | None => None
  };
