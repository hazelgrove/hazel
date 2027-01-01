type edit =
  | Typing
  | Deletion
  | Paste
  | Completion;

let after_edit:
  (
    ~root: Sort.t,
    ~enabled: bool,
    ~edit: edit,
    ~before_pieces: option(Id.Map.t(unit))=?,
    ~before: Zipper.t,
    Zipper.t
  ) =>
  Zipper.t;
