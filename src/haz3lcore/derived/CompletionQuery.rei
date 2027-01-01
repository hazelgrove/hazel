/* The caret's chips and the missing shard Tab can drop when no offer owns the caret. */
let at_caret:
  (~seg: Segment.t=?, Zipper.t) =>
  (list(CanonicalCompletion.insertion), option(Tile.t));
let chips_at_caret:
  (~seg: Segment.t=?, Zipper.t) => list(CanonicalCompletion.insertion);
let chip_at_caret:
  (~seg: Segment.t=?, Zipper.t) => option(CanonicalCompletion.insertion);
let accepts_right_hole: Zipper.t => bool;
let spaced_delimiter: string => bool;
let padding:
  (Zipper.t, CanonicalCompletion.delimiter_info) => (string, string);
let next_input:
  Zipper.t =>
  option(
    (
      Zipper.t,
      option(Util.Id.t),
      [
        | `Plain(string)
        /* Text through the delimiter, then the preview's trailing space. */
        | `ProtectHoles(string, string)
      ],
    ),
  );
let tab_action: (~seg: Segment.t=?, Zipper.t) => option(Action.t);
/* Includes inline suggestions and Put_down. None means navigation. */
let tab_edit: Zipper.t => option(Action.t);
