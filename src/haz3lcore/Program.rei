/* A cell owns a slice including its trivia. Its zipper is local, even
   when the caret is within a tile several levels below the slice. */
type cell = {
  root: Sort.t,
  id: Id.t,
  zipper: Zipper.t,
};
type t;
let whole: Zipper.t => t;
let divide: (~root: Sort.t, ~prefer: Id.t=?, t) => t;
let cells: t => list(cell);
let active: t => option(cell);
let join: t => Zipper.t;
let place: (cell, t) => option(Zipper.t);
/* Use the local zipper in place of the cell at [id]. The edit sees
   its real neighbours, including shards it may need to reassemble.
   Recut afterwards so it can change item boundaries. If no cell has
   that id any more, nothing is edited: [place] tells. */
let edit: (cell, Zipper.t => Zipper.t, t) => t;
/* Local movement and layout require a convex segment. Put the
   temporary end hole on the copy and take it off before an edit. */
let for_editor: (~first: bool, cell) => Zipper.t;
let from_editor: (~first: bool, cell, Zipper.t) => cell;
let place_editor: (Id.t, Zipper.t, t) => option(Zipper.t);
let has_padding: (Id.t, Segment.t) => bool;
/* Whether only the temporary end hole is to the right of the caret. */
let before_padding: (Id.t, Zipper.t) => bool;

/* If the caret is inside this module literal, return the member
   zipper and the operation that puts it back in its context. */
let within: (Id.t, Zipper.t) => option((Zipper.t, Zipper.t => Zipper.t));
