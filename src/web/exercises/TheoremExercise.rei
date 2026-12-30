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
[@deriving (show({ with_path: false }), sexp, yojson)]
type persistent_spec = {
  id: Haz3lcore.Id.t,
  title: string,
  module_name: string,
  prompt: string,
  max_points: int,
  prelude: Haz3lcore.PersistentZipper.t,
  lemmas: Haz3lcore.PersistentZipper.t,
  theorem: Haz3lcore.PersistentZipper.t,
};
let of_persistent: persistent_spec => spec;
let blank_spec: (~title: string, ~module_name: string) => spec;
