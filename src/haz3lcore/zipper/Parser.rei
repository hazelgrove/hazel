let segment_cache: ref(option((string, Segment.t)));
let set_segment_cache: (option(Segment.t), string) => unit;
let boundary_merges: (string, Zipper.t) => bool;
let try_segment_paste: (string, Zipper.t, ~root: Sort.t) => option(Zipper.t);
let to_zipper:
  (~root: Sort.t, ~zipper_init: Zipper.t=?, string) => option(Zipper.t);
let is_split_point: (string, Zipper.t) => bool;
let strip_trailing_grout: Segment.t => Segment.t;
let to_segment: (string, ~root: Sort.t) => option(Segment.t);
let has_balanced_delimiters: string => bool;
let fast_paste_blocker: (string, Zipper.t, ~root: Sort.t) => option(string);
let fast_paste:
  (string, Zipper.t, ~root: Sort.t) => Core.result(Zipper.t, string);
let can_splice_paste: (string, Zipper.t, ~root: Sort.t) => bool;
let splice_paste: (string, Zipper.t, ~root: Sort.t) => option(Zipper.t);
let to_term: (string, ~root: Sort.t) => option(Language.Exp.t);
