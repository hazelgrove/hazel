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
/* The same rule without the complete-root shortcut, also used by the
   thorough paste path with its wider test for orphans. */
let go_with: (~thorough: bool, ~root: Sort.t, t) => t;
let go: (~root: Sort.t, t) => t;
let go_thorough: (~root: Sort.t, t) => t;
