/* The unsettled edit and the id, if any, for the replacement hole
   at the caret. Discard it if settling this edit needs no such hole. */
let go:
  (~program: Zipper.t=?, Action.destruct, Zipper.t, ~root: Sort.t) =>
  option((Zipper.t, option(Util.Id.t)));
/* Spaces before the caret and whether they fit the automatic indent,
   when that line starts in the editor. */
let indentation: (~program: Zipper.t, Zipper.t) => option((int, bool));
