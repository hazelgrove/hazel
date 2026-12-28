open Haz3lcore;
type t =
  | Up
  | Down
  | In
  | Out
  | Copy
  | Remove
  | Choose
  | Rename
  | Cell
  | Zoom
  | Menu;
let commands: list(t);
let label:
  (~overrides: list((string, option(string)))=?, t) => (string, string);
let of_key:
  (~overrides: list((string, option(string)))=?, string) => option(t);
type block = {
  parent: option(Id.t),
  siblings: Outline.t,
};
let block: (~entries: Outline.t, ~paths: EntryPath.t, Id.t) => block;
let choose:
  (
    ~range: bool,
    ~anchor: option(Id.t),
    ~selected: list(Id.t),
    block,
    Id.t
  ) =>
  list(Id.t);
type action =
  | Select
  | Show
  | RenameAt(Id.t)
  | OpenCell(Id.t)
  | ZoomInto(Id.t)
  | Edit(EntryEdit.op);
let resolve: (block, list(Id.t), t) => Core.result(action, string);
let landing:
  (~module_: bool, ~result: bool, ~fraction: float, Id.t) =>
  (string, EntryEdit.place);
let check:
  (~root: Sort.t, ~program: Segment.t, block, list(Id.t), EntryEdit.op) =>
  Core.result(option(Id.t), string);
