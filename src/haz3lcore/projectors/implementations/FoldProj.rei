[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  text: string,
  expanded: bool,
  always_render: bool,
};
module M: ProjectorBase.Projector;
