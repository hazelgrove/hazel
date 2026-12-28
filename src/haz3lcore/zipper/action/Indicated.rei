[@deriving show]
type relation =
  | Parent
  | Sibling;
type piece = {
  piece: Piece.t,
  side: Util.Direction.t,
  relation,
};
/* The piece itself. A label still indicates its label before the
   decoration rule points to the projection instead. */
let for_syntax: ZipperBase.t => option(piece);
let for_decoration: ZipperBase.t => option(piece);
/* As for_index, before treating the label of a projection as its dot.
   For navigation: a malformed label can hold a definition of its own. */
let at_caret: ZipperBase.t => option(piece);
let for_index: ZipperBase.t => option(piece);
let direction: ZipperBase.t => option(Util.Direction.t);
let index: ZipperBase.t => option(Util.Id.t);
/* The decorated piece and its binding, without borrowing a proxy's sites. */
let site: ZipperBase.t => option(Util.Id.t);
let binding: (ZipperBase.t, PageStatics.t) => option(Util.Id.t);
/* For an unindicated caret only. */
let proxy: ZipperBase.t => option((Util.Id.t, Language.Secondary.cls));
let borrowed:
  ((Util.Id.t, Language.Secondary.cls), Language.Info.t) => Language.Info.t;
let ci_of: (ZipperBase.t, PageStatics.t) => option(Language.Statics.Info.t);
let presented_ci:
  (ZipperBase.t, PageStatics.t) => option(Language.Statics.Info.t);
let entry_value:
  (ZipperBase.t, PageStatics.t) => option(Language.Statics.Info.t);
/* Only a preview may use the last types. Acceptance uses the current ones. */
let ci_for_completion:
  (~preview: bool=?, ZipperBase.t, PageStatics.t) =>
  option(Language.Statics.Info.t);
