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
/* The info shown for a term with this info: mostly the same */
let presented:
  (Language.Statics.Map.t, option(Language.Statics.Info.t)) =>
  option(Language.Statics.Info.t);
let presented_ci:
  (ZipperBase.t, Language.Statics.Map.t) => option(Language.Statics.Info.t);
let entry_value:
  (ZipperBase.t, Language.Statics.Map.t) => option(Language.Statics.Info.t);
let ci_for_completion:
  (ZipperBase.t, Language.Statics.Map.t) => option(Language.Statics.Info.t);
/* Neighbors of the token on the left and whether it has arguments. */
let around_token: ZipperBase.t => (Siblings.t, bool);
