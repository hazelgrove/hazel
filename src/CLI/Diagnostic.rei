/* Compiler-style diagnostics: a message with the offending source line and a
   caret under the term's columns. */

let lines_of_string: string => array(string);
let slice_columns: (string, int, int) => string;
let suffix_from_column: (string, int) => string;
/* The general form, headed `severity: message`. When the term has no
   measured location, `fallback` is printed below the header instead of the
   source excerpt. */
let format_diagnostic_with_location:
  (
    ~severity: string,
    ~message: string,
    ~fallback: string=?,
    ~span: Haz3lcore.Measured.measurement=?,
    ~source: string,
    ~path: string,
    Haz3lcore.Measured.t,
    Util.Id.t
  ) =>
  string;
let format_error_with_location:
  (
    ~source: string,
    ~path: string,
    ~info_map: Language.Statics.Map.t,
    Haz3lcore.Measured.t,
    Language.Info.t
  ) =>
  option(string);
let format_warning_with_location:
  (
    ~source: string,
    ~path: string,
    ~info_map: Language.Statics.Map.t,
    Haz3lcore.Measured.t,
    Language.Info.t
  ) =>
  option(string);
