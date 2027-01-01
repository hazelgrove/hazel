[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  zipper: string,
  backup_text: string,
};
let to_string: Zipper.t => string;
let persist: Zipper.t => t;
/* Compare text, manual and multi probes, and projector models. */
let changed_from_zipper: (~original: Zipper.t, Zipper.t) => bool;
/* Skip persistence when those still match the original. */
let persist_changed: (~original: Zipper.t, Zipper.t) => option(t);
let of_text: string => t;
let of_slide_text: string => t;
let slow_parse_note: (~source: string, ~why: string, string) => string;
/* The fast reading before and after loading, without the file's final newline. */
let fast_load:
  (~spans: ref(SourceSpans.t)=?, ~root: Sort.t, string) =>
  Core.result((Segment.t, Zipper.t), string);
/* With ~spans, record source positions for the CLI's expression input.
   Read the map only on success. */
let parse_text:
  (~spans: ref(SourceSpans.t)=?, ~source: string, ~root: Sort.t, string) =>
  option(Zipper.t);
let from_backup_text: (string, ~root: Sort.t) => Zipper.t;
let unpersist: (t, ~root: Sort.t) => Zipper.t;
let changed_from_source: (~root: Sort.t, t, Zipper.t) => bool;
