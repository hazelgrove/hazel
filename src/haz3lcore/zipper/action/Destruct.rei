/* The unsettled edit and the id, if any, for the replacement hole
   at the caret. Discard it if settling this edit needs no such hole. */
let go:
  (~new_member: bool=?, Action.destruct, Zipper.t, ~root: Sort.t) =>
  option((Zipper.t, option(Util.Id.t)));
