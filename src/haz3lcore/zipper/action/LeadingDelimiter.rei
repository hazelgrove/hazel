let is_first_shard_delimiter: Tile.t => bool;

type edit =
  | Typing
  | Deletion
  | Paste
  | Completion;

let after_edit:
  (~governing_lb: Zipper.t => option(Id.t), ~enabled: bool, ~edit: edit, ~before: Zipper.t, Zipper.t) => Zipper.t;
