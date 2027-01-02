[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  zipper: string,
  backup_text: string,
};
let to_string: Zipper.t => string;
let persist: Zipper.t => t;
/* `None` if text, manual and multi probes, and projector models still match `original`. */
let persist_changed: (~original: Zipper.t, Zipper.t) => option(t);
let of_text: string => t;
let of_slide_text: string => t;
let slow_parse_note: (~source: string, ~why: string, string) => string;
type loaded = {
  segment: Segment.t,
  zipper: Zipper.t,
  dropped_refractors: Core.Int.Set.t,
};
/* The fast reading before and after loading, without the file's final newline. */
let fast_load: (~root: Sort.t, string) => Core.result(loaded, string);
/* Measure every piece of `zipper` at its position in `source`, expanding
   projectors and refractors and restoring dropped triggers and source gaps.
   Pass `Some(dropped)` from `fast_load` (which may add grouping parens), or
   `None` for a slow-parsed zipper (which never adds grouping parens). */
let source_positions:
  (~dropped: option(Core.Int.Set.t), string, Zipper.t) => Measured.t;
/* Parse text (fast-first) and measure its source positions in one pass. */
let parse_with_positions:
  (~source: string, ~root: Sort.t, string) => option((Zipper.t, Measured.t));
let parse_text: (~source: string, ~root: Sort.t, string) => option(Zipper.t);
let from_backup_text: (string, ~root: Sort.t) => Zipper.t;
let unpersist: (t, ~root: Sort.t) => Zipper.t;
let changed_from_source: (~root: Sort.t, t, Zipper.t) => bool;
