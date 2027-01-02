/* Format 2 records whether each hole was written. Check it before
   attempting to recover a damaged zipper from its backup text. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type format = int;
let current_format: format;

[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  format,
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
/* The fast reading before and after loading, without the file's final newline. */
let fast_load:
  (~root: Sort.t, string) => Core.result((Segment.t, Zipper.t), string);
let parse_text: (~source: string, ~root: Sort.t, string) => option(Zipper.t);
let from_backup_text: (string, ~root: Sort.t) => Zipper.t;
let unpersist: (t, ~root: Sort.t) => Zipper.t;
let changed_from_source: (~root: Sort.t, t, Zipper.t) => bool;
