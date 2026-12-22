/* Compiler-style diagnostics: a message with the offending source line and a
   caret under the term's columns. */

let lines_of_string: string => array(string);
let slice_columns: (string, int, int) => string;
let suffix_from_column: (string, int) => string;
/* `path:line:column`, counting from one. */
let location: (~path: string, Util.Point.t) => string;
type error = {
  message: string,
  /* None if the term has no position in the source. */
  origin: option(Util.Point.t),
  /* The message with its source excerpt. */
  report: string,
};
/* The program's syntax errors, then its static errors, each in source order.
   `segment` is the program as written, `info_map` the statics of the program
   as completed. */
let errors:
  (
    ~source: string,
    ~path: string,
    ~info_map: Language.Statics.Map.t,
    Haz3lcore.Measured.t,
    Haz3lcore.Segment.t
  ) =>
  list(error);
let format_warning_with_location:
  (
    ~source: string,
    ~path: string,
    ~info_map: Language.Statics.Map.t,
    Haz3lcore.Measured.t,
    Language.Info.t
  ) =>
  option(string);
