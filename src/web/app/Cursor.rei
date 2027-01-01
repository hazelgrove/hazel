type cursor('update) = {
  info: option(Language.Info.t),
  inspected: option(Language.Info.t),
  /* The value of the tuple entry whose label is inspected, if it is one. */
  entry_value: option(Language.Info.t),
  implied_hole: Core.Lazy.t(option(Language.Info.t)),
  selection: option(Haz3lcore.Segment.t),
  indicated_piece: option(Haz3lcore.Piece.t),
  editor: option(Haz3lcore.Editor.t),
  editor_read_only: bool,
  editor_action: Haz3lcore.Action.t => option('update),
  undo_action: option('update),
  redo_action: option('update),
  error_ids: list(Util.Id.t),
  /* Errors in syntax the indicated projector folds away, which its own
     info does not show. */
  folded_error_ids: list(Util.Id.t),
  contextual_actions: list(ContextualAction.t),
};
let map: ('a => 'b, cursor('a)) => cursor('b);
let map_opt: ('a => option('b), cursor('a)) => cursor('b);
let has_caret: cursor(_) => bool;

let empty: cursor('a);
let indicated_id: cursor(_) => option(Util.Id.t);
/* The projector that the caret is on */
let indicated_projector: cursor(_) => option(Haz3lcore.Base.projector);
let with_actions: (list(ContextualAction.t), cursor('a)) => cursor('a);
let (let+): (cursor('a), 'a => 'b) => cursor('b);
let syntax_label: option(Haz3lcore.Piece.t) => string;
