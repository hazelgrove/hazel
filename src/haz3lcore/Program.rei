/* The cut only changes the outer siblings. A selection spanning
   several items makes them one cell until it is put down. */
type cell = {
  id: Id.t,
  zipper: Zipper.t,
};
type t;
/* At a shared edge prefer the given pane or the owner of the jump target.
   Pass the editor's already assembled segment for this zipper when available. */
let divide:
  (~root: Sort.t, ~prefer: Id.t=?, ~assembled: Segment.t=?, Zipper.t) => t;
let active: t => cell;
/* Make editor copies just for the requested ids, in source order. */
let cells: (~keep: (Id.t, Segment.t) => bool=?, t) => list(cell);
let join: t => Zipper.t;
/* Reattach a local caret and selection before applying the action.
   None means the editor no longer belongs to this division. */
let place: (t, cell) => option(Zipper.t);

/* The pane, its assembled pieces with any offer visible and a way back.
   Leave a leading break to the border and restore it before a whole edit. */
let editor: (t, cell) => (Zipper.t, Segment.t, Zipper.t => cell);

/* The visible zipper, its place and whether it has adjacent items. */
let focus: t => (Zipper.t, Zipper.t => Zipper.t, bool);

/* Cut just inside the given module literal, with a way back to its place. */
let within: (Id.t, Zipper.t) => option((Zipper.t, Zipper.t => Zipper.t));
let single: (~assembled: Segment.t=?, Id.t, Zipper.t) => t;
