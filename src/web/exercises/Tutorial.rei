[@deriving (show({with_path: false}), sexp, yojson)]
type wrong_impl('code) = {
  impl: 'code,
  hint: string,
};
[@deriving (show({with_path: false}), sexp, yojson)]
type hidden_tests('code) = {
  tests: 'code,
  hints: list(string),
};
[@deriving (show({with_path: false}), sexp, yojson)]
type hint = string;
[@deriving (show({with_path: false}), sexp, yojson)]
type syntax_test = (hint, SyntaxTest.predicate);
[@deriving (show({with_path: false}), sexp, yojson)]
type syntax_tests = list(syntax_test);
[@deriving (show({with_path: false}), sexp, yojson)]
type your_tests('code) = {
  tests: 'code,
  required: int,
  provided: int,
};
[@deriving (show({with_path: false}), sexp, yojson)]
type point_distribution = {
  test_validation: int,
  mutation_testing: int,
  impl_grading: int,
};
[@deriving (show({with_path: false}), sexp, yojson)]
type p('code) = {
  id: Haz3lcore.Id.t,
  title: string,
  version: int,
  module_name: string,
  prompt: string,
  display_hint: string,
  task_reference: option(string),
  your_impl: 'code,
  hidden_tests: hidden_tests('code),
  solution: option('code),
  wrapper: bool,
  show_report: bool,
};
let id_of: p('a) => Haz3lcore.Id.t;
let path_of: p('a) => SlidePath.t;
let probes_folder: string;
let is_probes_lesson: p('a) => bool;
[@deriving (show({with_path: false}), sexp, yojson)]
type pos =
  | YourImpl
  | HiddenTests;
[@deriving (show({with_path: false}), sexp, yojson)]
type spec = p(Haz3lcore.Zipper.t);
[@deriving (show({with_path: false}), sexp, yojson)]
type transitionary_spec = p(string);
let map: (p('a), 'a => 'b, 'a => 'b) => p('b);
[@deriving (show({with_path: false}), sexp, yojson)]
type eds = p(Haz3lcore.Editor.t);
[@deriving (show({with_path: false}), sexp, yojson)]
type state = {eds};
[@deriving (show({with_path: false}), sexp, yojson)]
type persistent_state = list((pos, Haz3lcore.PersistentZipper.t));
let main_editor_of_state: (~selection: pos, p('a)) => 'a;
let put_main_editor: (~selection: pos, p('a), 'a) => p('a);
let editors: p('a) => list('a);
let editor_positions: list(pos);
let positioned_editors: p('a) => list((pos, 'a));
let zipper_of_code: string => Haz3lcore.Zipper.t;
let transition: transitionary_spec => spec;
[@deriving (show({with_path: false}), sexp, yojson)]
type persistent_spec = p(Haz3lcore.PersistentZipper.t);
let of_persistent: persistent_spec => spec;
let is_editable: (pos, ~instructor_mode: bool) => bool;
module TermItem: {
  type t = {
    term: Language.Exp.t,
    editor: Haz3lcore.Editor.t,
  };
};
module StaticsItem: {
  type t = Haz3lcore.CachedStatics.t;
};
[@deriving (show({with_path: false}), sexp, yojson)]
type stitched('a) = {
  user_impl: 'a,
  hidden_tests: 'a,
};
let map_stitched: ((pos, 'a) => 'b, stitched('a)) => stitched('b);
let get_stitched: (pos, stitched('a)) => 'a;
let map2_stitched:
  ((pos, 'a, 'b) => 'c, stitched('a), stitched('b)) => stitched('c);
let put_stitched: (pos, stitched('a), 'a) => stitched('a);
let wrap: (Language.Exp.t, Haz3lcore.Editor.t) => TermItem.t;
let term_of: Haz3lcore.Editor.t => Language.Exp.t;
let stitch_term: p(Haz3lcore.Editor.t) => stitched(TermItem.t);
let user_impl_key: string;
let hidden_tests_key: string;
let key_for_statics: pos => string;
let pos_of_key: string => pos;
let editor_pp: (Format.formatter, Haz3lcore.Editor.t) => unit;
let export_module: ('a, state) => string;
let transitionary_editor_pp: (Format.formatter, Haz3lcore.Editor.t) => unit;
let export_transitionary_module: ('a, state) => string;
[@deriving (show({with_path: false}), sexp, yojson)]
type persistent_tutorial_mode = list((pos, Haz3lcore.PersistentZipper.t));
let unpersist:
  (
    ~instructor_mode: bool,
    Core.List.Assoc.t(pos, Haz3lcore.PersistentZipper.t),
    spec
  ) =>
  spec;
