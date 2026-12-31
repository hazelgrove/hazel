open Language;

/* The old binder, if any, and its replacement. */
type change = (option(Binding.t), Binding.t);
let bindings: Info.t => Binding.s;

/* Supply a zipper with the replacement pattern, or use the same binder
   id on both sides to rename in place. Names must already be valid.
   Recheck in the same context to detect capture. */
let apply:
  (
    ~before: Statics.Map.t,
    ~recheck: Zipper.t => Statics.Map.t,
    list(change),
    Zipper.t
  ) =>
  result((Zipper.t, Statics.Map.t), string);
