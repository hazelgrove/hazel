type edit =
  | Typing
  | Deletion
  | Paste
  | Completion;

let after_edit:
  (~enabled: bool, ~edit: edit, ~before: Zipper.t, Zipper.t) => Zipper.t;
