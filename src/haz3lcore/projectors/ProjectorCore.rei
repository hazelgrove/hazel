module Kind = Language.ProjectorKind;
module Placement = Language.ProjectorPlacement;
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t('syntax) = {
  id: Util.Id.t,
  kind: Kind.t,
  syntax: 'syntax,
  model: string,
  placement: Placement.t,
  show_syntax: bool,
};
let mk:
  (
    ~id: Util.Id.t=?,
    ~placement: Placement.t=?,
    ~show_syntax: bool=?,
    Kind.t,
    'a,
    string
  ) =>
  t('a);
let toggle_show_syntax: t('a) => t('a);
let toggle_placement: t('a) => t('a);
module Shape = Util.ProjectorShape;
let shapes: t('a) => Nibs.shapes;
