module M: ProjectorBase.Projector;

let represents: (~source: string, ~text: string) => bool;
let string_of: Language.TermBase.any_t => option(string);
/* Only the deletion that makes multiline text single-line changes its
 * presentation. Existing single-line projectors and ordinary edits stay put.
 * Browser selection offsets are UTF-16; the resulting code caret is graphemes. */
let joined_string:
  (string, int, int, Util.Direction.t) => option((string, int));
