/* Compiler-style diagnostics: a message with the offending source line and a
   caret under the term's columns. */

let lines_of_string: string => array(string);
let slice_columns: (string, int, int) => string;
let suffix_from_column: (string, int) => string;
/* `path:line:column`, counting from one. */
let location: (~path: string, Util.Point.t) => string;
let span:
  (~info_map: Language.Statics.Map.t, Haz3lcore.SourceSpans.t, Util.Id.t) =>
  option(Haz3lcore.Measured.measurement);
type error = {
  message: string,
  /* None if the term has no position in the source. */
  origin: option(Util.Point.t),
  /* The message with its source excerpt. */
  report: string,
};
/* The program's syntax and static errors, in order of their position.
   `segment` is the program as parsed, `info_map` the statics of the program
   as completed. */
let errors:
  (
    ~lines: array(string),
    ~path: string,
    ~unclosed: option((string, string)),
    ~info_map: Language.Statics.Map.t,
    Haz3lcore.SourceSpans.t,
    Haz3lcore.Segment.t
  ) =>
  list(error);
let warnings:
  (
    ~lines: array(string),
    ~path: string,
    ~info_map: Language.Statics.Map.t,
    Haz3lcore.SourceSpans.t
  ) =>
  list(string);
