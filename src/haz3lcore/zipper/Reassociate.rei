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
let tokens_of_segment: Segment.t => list(Token.t);
/* `was` is the code before the edit, if that was one key typed or deleted. */
let go: (~was: t=?, ~root: Sort.t, t) => t;
let go_thorough: (~root: Sort.t, t) => t;
