[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  zipper: string,
  backup_text: string,
};
let to_string: Zipper.t => string;
let persist: Zipper.t => t;
/* `None` if it is still `original`. */
let if_changed: (~equal: ('a, 'a) => bool, ~original: 'a, 'a) => option('a);
let same_text: (Zipper.t, Zipper.t) => bool;
/* `if_changed` by `same_text`, persisted. */
let persist_changed: (~original: Zipper.t, Zipper.t) => option(t);
let of_text: string => t;
let of_slide_text: string => t;
let slow_parse_note: (~source: string, ~why: string, string) => string;
let parse_text: (~source: string, ~root: Sort.t, string) => option(Zipper.t);
let from_backup_text: (string, ~root: Sort.t) => Zipper.t;
let unpersist: (t, ~root: Sort.t) => Zipper.t;
