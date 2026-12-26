module Kind = Language.ProjectorKind;
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t('syntax) = {
  id: Util.Id.t,
  kind: Kind.t,
  syntax: 'syntax,
  model: string,
};
let mk: (~id: Util.Id.t=?, Kind.t, 'a, string) => t('a);
module Shape = Util.ProjectorShape;
let shapes: t('a) => Nibs.shapes;
