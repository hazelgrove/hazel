[@deriving show]
type relation =
  | Parent
  | Sibling;
type piece = {
  piece: Piece.t,
  side: Util.Direction.t,
  relation,
};
let for_decoration: ZipperBase.t => option(piece);
let for_index: ZipperBase.t => option(piece);
let direction: ZipperBase.t => option(Util.Direction.t);
let index: ZipperBase.t => option(Util.Id.t);
let ci_of:
  (ZipperBase.t, Language.Statics.Map.t) => option(Language.Statics.Info.t);
let presented_ci:
  (ZipperBase.t, Language.Statics.Map.t) => option(Language.Statics.Info.t);
/* What the indicated label names, if a label is indicated. */
let named_by_label:
  (ZipperBase.t, Language.Statics.Map.t) => option(Language.Info.named);
let ci_for_completion:
  (ZipperBase.t, Language.Statics.Map.t) => option(Language.Statics.Info.t);
