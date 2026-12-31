/* Auto-probe mode (threaded from Settings through Editor.calculate into
 * AutoProbePerform):
 *   Off   — no automatic probes (manual probes still work)
 *   Caret — probe the top-level definition (or bare expression) the caret is in
 *   All   — probe the whole program, one probe per source row */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t =
  | Off
  | Caret
  | All;
