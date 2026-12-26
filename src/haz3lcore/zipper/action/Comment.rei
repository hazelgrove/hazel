type line_class =
  | Code
  | Comment
  | Mixed
  | Empty;
/* What it leaves is not settled: see Settle. */
let go: (Zipper.t, ~root: Sort.t) => option(Zipper.t);
