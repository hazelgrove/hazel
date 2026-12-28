type line_class =
  | Code
  | Comment
  | Mixed
  | Empty;
let go: (Zipper.t, ~root: Sort.t) => option(Zipper.t);
