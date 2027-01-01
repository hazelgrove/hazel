let chips_at_caret:
  (~seg: Segment.t=?, Zipper.t) => list(CanonicalCompletion.insertion);
let chip_at_caret:
  (~seg: Segment.t=?, Zipper.t) => option(CanonicalCompletion.insertion);
let padding:
  (Zipper.t, CanonicalCompletion.delimiter_info) => (string, string);
let next_input:
  Zipper.t =>
  option(
    (
      Zipper.t,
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
