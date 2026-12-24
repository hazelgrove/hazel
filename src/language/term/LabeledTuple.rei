[@deriving (show({ with_path: false }), sexp, yojson)]
type label = string;
let equal_label: (string, string) => bool;
let get_duplicate_labels_base: list(label) => list(label);
let get_duplicate_labels:
  ('a => option((label, 'b)), list('a)) => list(label);
let find_label: ('a => option((label, 'a)), list('a), label) => option('a);
let extension:
  (list((option(label), 'a)), list((option(label), 'a))) =>
  list((option(label), 'a));
