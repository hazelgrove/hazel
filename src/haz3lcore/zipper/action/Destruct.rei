/* The unsettled edit and the id, if any, for the replacement hole
   at the caret. Discard it if settling this edit needs no such hole. */
let go:
  (Action.destruct, Zipper.t, ~root: Sort.t) =>
  option((Zipper.t, option(Util.Id.t)));

/* Swap the two characters around a bare caret (macOS Ctrl+T), staying
   within the current line and keeping quote/comment delimiters intact. */
let transpose: (Zipper.t, ~root: Sort.t) => option(Zipper.t);
