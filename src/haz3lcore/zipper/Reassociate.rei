type t = ZipperBase.t;
type request = {
  left: list(Token.t),
  right: list(Token.t),
};
type repair_stats = {
  complete_multitiles: int,
  incomplete_multitiles: int,
  preserved_anchors: int,
};
let go: (t, ~root: Sort.t) => t;
let go_thorough: (t, ~root: Sort.t) => t;
