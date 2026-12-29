/* The cut only changes the outer siblings. A selection spanning
   several items makes them one cell until it is put down. */
type cell = {
  id: Id.t,
  zipper: Zipper.t,
};
type t;
let divide: (~root: Sort.t, ~prefer: Id.t=?, Zipper.t) => t;
let active: t => cell;
/* A live editor segment with its selection put down. */
let pieces: Zipper.t => Segment.t;
/* Make editor copies just for the requested ids, in source order. */
let cells: (~keep: (Id.t, Segment.t) => bool=?, t) => list(cell);
let join: t => Zipper.t;
/* Reattach a local caret and selection before applying the action.
   None means the editor no longer belongs to this division. */
let place: (t, cell) => option(Zipper.t);

/* Leave a leading break to the border, and restore it before a whole edit. */
let editor: (t, cell) => (Zipper.t, Zipper.t => cell);

/* Cut just inside the given module literal, with a way back to its place. */
let within: (Id.t, Zipper.t) => option((Zipper.t, Zipper.t => Zipper.t));
let single: (Id.t, Zipper.t) => t;
