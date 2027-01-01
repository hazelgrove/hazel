[@deriving (show({ with_path: false }), sexp, yojson)]
type hint = string;
[@deriving (show({ with_path: false }), sexp, yojson)]
type wrong_impl('code) = {
  impl: 'code,
  hint,
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type hidden_tests('code) = {
  tests: 'code,
  hints: list(hint),
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type syntax_test = (hint, SyntaxTest.predicate);
[@deriving (show({ with_path: false }), sexp, yojson)]
type syntax_tests = list(syntax_test);
[@deriving (show({ with_path: false }), sexp, yojson)]
type your_tests('code) = {
  tests: 'code,
  required: int,
  provided: int,
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type point_distribution = {
  test_validation: int,
  mutation_testing: int,
  impl_grading: int,
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type p('code) = {
  id: Haz3lcore.Id.t,
  title: string,
  module_name: string,
  prompt: string,
  point_distribution,
  prelude: 'code,
  correct_impl: 'code,
  your_tests: your_tests('code),
  your_impl: 'code,
  hidden_bugs: list(wrong_impl('code)),
  hidden_tests: hidden_tests('code),
  syntax_tests,
};
type record = p(Haz3lcore.Zipper.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type pos =
  | Prelude
  | CorrectImpl
  | YourTestsValidation
  | YourTestsTesting
  | YourImpl
  | HiddenBugs(int)
  | HiddenTests;
[@deriving (show({ with_path: false }), sexp, yojson)]
type spec = p(Haz3lcore.Zipper.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type transitionary_spec = p(string);
let map: (p('a), 'a => 'b, 'a => 'b) => p('b);
[@deriving (show({ with_path: false }), sexp, yojson)]
type eds = p(Haz3lcore.Editor.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type state = {eds};
/* What is saved of an exercise. What only an instructor can edit is there only
   if it differs from the exercise's own (PersistentZipper.if_changed). */
[@deriving (show({ with_path: false }), sexp, yojson)]
type persistent_state = {
  editors: list((pos, Haz3lcore.PersistentZipper.t)),
  [@sexp.option]
  title: option(string),
  [@sexp.option]
  hidden_bugs: option(list(wrong_impl(Haz3lcore.PersistentZipper.t))),
  [@sexp.option]
  prompt: option(string),
  [@sexp.option]
  point_distribution: option(point_distribution),
  [@sexp.option]
  required: option(int),
  [@sexp.option]
  module_name: option(string),
  [@sexp.option]
  syntax_tests: option(list(syntax_test)),
  [@sexp.option]
  hidden_test_hints: option(list(string)),
};
let main_editor_of_state: (~selection: pos, p('a)) => 'a;
let put_main_editor: (~selection: pos, p('a), 'a) => p('a);
let editors: p('a) => list('a);
let positioned_editors: p('a) => list((pos, 'a));
[@deriving (show({ with_path: false }), sexp, yojson)]
type persistent_spec = p(Haz3lcore.PersistentZipper.t);
let of_persistent: persistent_spec => spec;
let eds_of_spec:
  (p(Haz3lcore.Zipper.t), ~settings: Language.CoreSettings.t) =>
  p(Haz3lcore.Editor.Model.t);
let is_editable: (pos, ~instructor_mode: bool) => bool;
let shown_in: (pos, ~instructor_mode: bool) => bool;
let update_exercise_title: (state, string) => state;
let add_buggy_impl: state => state;
let delete_buggy_impl: (state, int) => state;
let update_exercise_prompt: (state, string) => state;
let update_test_val_rep: (state, int, int) => state;
let update_mut_test_rep: (state, int, list(string)) => state;
let update_impl_grd_rep: (state, int, list(string)) => state;
let update_syntax_rep: (state, list(string)) => state;
let update_module_name: (state, string) => state;
module TermItem: {
  type t = {
    term: Language.Exp.t,
    editor: Haz3lcore.Editor.t,
  };
};
module StaticsItem: {
  type t = Haz3lcore.CachedStatics.t;
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type stitched('a) = {
  test_validation: 'a,
  user_impl: 'a,
  user_tests: 'a,
  prelude: 'a,
  instructor: 'a,
  hidden_bugs: list('a),
  hidden_tests: 'a,
};
let map_stitched: ((pos, 'a) => 'b, stitched('a)) => stitched('b);
let get_stitched: (pos, stitched('a)) => 'a;
let map2_stitched:
  ((pos, 'a, 'b) => 'c, stitched('a), stitched('b)) => stitched('c);
let put_stitched: (pos, stitched('a), 'a) => stitched('a);
/* The editors, each from the cell at its own position. */
let unstitch: (p('a), stitched('a)) => p('a);
let stitch_term: p(Haz3lcore.Editor.t) => stitched(TermItem.t);
let key_for_statics: pos => string;
let pos_of_key: string => pos;
let editor_pp: (Format.formatter, Haz3lcore.Editor.t) => unit;
let export_module: state => string;
let export_transitionary_module: ('a, state) => string;
let blank_spec:
  (
    ~title: string,
    ~module_name: string,
    ~point_distribution: point_distribution,
    ~required_tests: int,
    ~provided_tests: int,
    ~num_wrong_impls: int
  ) =>
  spec;
let persist: (state, ~spec: spec) => persistent_state;
/* What a student's export holds: nothing only an instructor can edit. */
let students_part: persistent_state => persistent_state;
let unpersist: (persistent_state, ~spec: spec) => state;
