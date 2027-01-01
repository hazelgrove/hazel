open Language;

/* The old binder, if any, and its replacement. */
type change = (option(Binding.t), Binding.t);
/* Pair names by position, refusing edits that would shift uses across
   a hole in a type parameter list. */
let changes: (Info.t, Info.t) => result(list(change), string);

/* Supply a zipper with the replacement pattern, or use the same binder
   id on both sides to rename in place. Names must already be valid.
   Recheck in the same context to detect capture and new errors. */
let apply:
  (
    ~before: Statics.Map.t,
    ~recheck: Zipper.t => Statics.Map.t,
    list(change),
    Zipper.t
  ) =>
  result(Zipper.t, string);
