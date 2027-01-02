type line_class =
  | Code
  | Comment
  | Mixed
  | Empty;
/* Settles the edit before selecting the toggled lines again. */
let go: (Zipper.t, ~root: Sort.t) => option(Zipper.t);
