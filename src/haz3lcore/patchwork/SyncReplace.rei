let sync_replace: (Zipper.t, FlatConvert.Doc.t) => Zipper.t;
let sync_to_parent:
  (~action: Action.t, ~old_zipper: Zipper.t, ~new_zipper: Zipper.t) => unit;
let sync_for_undo: (~old_zipper: Zipper.t, ~new_zipper: Zipper.t) => unit;
