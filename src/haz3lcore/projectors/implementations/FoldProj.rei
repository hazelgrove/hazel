[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  text: string,
  expanded: bool,
  always_render: bool,
};
let default: t;
module M: ProjectorBase.Projector;
