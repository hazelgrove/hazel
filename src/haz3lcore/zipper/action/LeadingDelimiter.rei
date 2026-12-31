type key = option((Id.t, int));
/* Each linebreak maps to the leading delimiter of its line, if any. */
let first_tokens: Segment.t => Id.Map.t(key);

let is_first_shard_delimiter: Tile.t => bool;

type edit =
  | Typing
  | Deletion
  | Paste
  | Completion;

let after_edit:
  (~enabled: bool, ~edit: edit, ~before: Zipper.t, Zipper.t) => Zipper.t;
