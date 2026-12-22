exception Exception;
[@deriving (show({ with_path: false }), sexp, yojson)]
type label = string;
let equal_label: (string, string) => bool;
let has_same_labels: (option((label, 'a)), option((label, 'b))) => bool;
let get_labels:
  ('a => option((label, 'b)), list('a)) => list(option(label));
let get_duplicate_labels_base: list(label) => list(label);
let get_duplicate_labels:
  ('a => option((label, 'b)), list('a)) => list(label);
let rearrange_base:
  (
    ~show_b: 'b => string=?,
    list(option(label)),
    list((option(label), 'b))
  ) =>
  list((option(label), 'b));
let rearrange:
  (
    'a => option((label, 'a)),
    'b => option((label, 'b)),
    list('a),
    list('b),
    (label, 'b) => 'b
  ) =>
  list('b);
let is_singleton_of: ('a => option((label, 'a)), list('a), label) => bool;
let find_label: ('a => option((label, 'a)), list('a), label) => option('a);
let extension:
  (list((option(label), 'a)), list((option(label), 'a))) =>
  list((option(label), 'a));
