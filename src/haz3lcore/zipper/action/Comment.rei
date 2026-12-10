type line_class =
  | Code
  | Comment
  | Mixed
  | Empty;
let classify: Segment.t => line_class;
let uncommented_text: Segment.t => string;
let insert_text: (Zipper.t, string, ~root: Sort.t) => Zipper.t;
let select_line: Zipper.t => Zipper.t;
let uncomment: (Zipper.t, ~root: Sort.t) => option(Zipper.t);
let toggle_single: (Zipper.t, ~root: Sort.t) => option(Zipper.t);
let classify_lines: Segment.t => line_class;
let reselect_lines: (Zipper.t, int) => Zipper.t;
let toggle_multi: (Zipper.t, ~root: Sort.t) => option(Zipper.t);
let go: (Zipper.t, ~root: Sort.t) => option(Zipper.t);
