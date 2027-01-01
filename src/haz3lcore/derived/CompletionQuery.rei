/* The caret's chips and the missing shard Tab can drop when no offer owns the caret. */
let at_caret:
  (~seg: Segment.t=?, Zipper.t) =>
  (list(CanonicalCompletion.insertion), option(Tile.t));
let chips_at_caret:
  (~seg: Segment.t=?, Zipper.t) => list(CanonicalCompletion.insertion);
let chip_at_caret:
  (~seg: Segment.t=?, Zipper.t) => option(CanonicalCompletion.insertion);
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
        /* Text through the delimiter, then its trailing space and
           whether to protect existing operand holes on the right. */
        | `ProtectHoles(string, string, bool)
      ],
      /* A separator to insert on the far side of the new operand. */
      option(Token.t),
    ),
  );
let tab_action: (~seg: Segment.t=?, Zipper.t) => option(Action.t);
/* Includes inline suggestions and Put_down. None means navigation. */
let tab_edit: Zipper.t => option(Action.t);
