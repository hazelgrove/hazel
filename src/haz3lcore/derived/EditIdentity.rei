/* The common prefix, replaced range, replacement and common suffix,
   in source order. Also used for exact edits within a captured list. */
let split_change:
  (~equal: ('a, 'a) => bool, list('a), list('a)) =>
  (list('a), list('a), list('a), list('a));
let reuse: (Piece.segment, Piece.segment) => Segment.t;
let index: Segment.t => Id.Map.t(Piece.t);
/* Preserve a closed subtree that the transformation cannot target.
   The enclosing tile must have kept its identity, form and shards. */
let restore:
  (~keep_children: Tile.t => bool=?, Segment.t, Segment.t) => Segment.t;

/* An edit of the source (MakeTerm.semantic_source), including all ids,
   independent of the caret, layout, clipboard and statics. Derive it once
   from what the page did. A list of relative changes skips surviving
   pieces between edits. Apply it to any exact copy of [before]. */
[@deriving sexp]
type edit;
let between: (~before: Segment.t, ~after: Segment.t) => edit;
let apply: (edit, Segment.t) => Segment.t;
