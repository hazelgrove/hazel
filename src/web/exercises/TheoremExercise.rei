[@deriving (show({ with_path: false }), sexp, yojson)]
type spec = {
  id: Haz3lcore.Id.t,
  title: string,
  module_name: string,
  prompt: string,
  max_points: int,
  prelude: Haz3lcore.Zipper.t,
  lemmas: Haz3lcore.Zipper.t,
  theorem: Haz3lcore.Zipper.t,
};
let blank_spec: (~title: string, ~module_name: string) => spec;
