module Kind = Language.ProjectorKind;
module Placement = Language.ProjectorPlacement;
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t('syntax) = {
  id: Util.Id.t,
  kind: Kind.t,
  syntax: 'syntax,
  model: string,
  placement: Placement.t,
};
let mk:
  (~id: Util.Id.t=?, ~placement: Placement.t=?, Kind.t, 'a, string) => t('a);
let toggle_placement: t('syntax) => t('syntax);
module Shape = Util.ProjectorShape;
let shapes: t('a) => Nibs.shapes;
