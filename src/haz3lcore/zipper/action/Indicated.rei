[@deriving show]
type relation =
  | Parent
  | Sibling;
type piece = {
  piece: Piece.t,
  side: Util.Direction.t,
  relation,
};
let has_concave_left_nib: Piece.t => bool;
let caret_facing_shape: (Util.Direction.t, Piece.t) => option(Nib.Shape.t);
let indicated:
  (~no_ws: bool, ~ign: Piece.t => bool, ZipperBase.t) => option(piece);
let for_decoration: ZipperBase.t => option(piece);
let for_index: ZipperBase.t => option(piece);
let shard_index: ZipperBase.t => option(int);
let direction: ZipperBase.t => option(Util.Direction.t);
let index: ZipperBase.t => option(Util.Id.t);
let ci_of:
  (ZipperBase.t, Language.Statics.Map.t) => option(Language.Statics.Info.t);
let ci_for_completion:
  (ZipperBase.t, Language.Statics.Map.t) => option(Language.Statics.Info.t);
