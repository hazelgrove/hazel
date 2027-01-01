[@deriving (show({ with_path: false }), sexp, yojson)]
type tree('a) = Util.Tree.p('a);
module Abbr: {
  type p('a) =
    | Just('a)
    | Abbr(option(index))
  [@deriving (show({ with_path: false }), sexp, yojson)]
  and index = int;
  let get_just: p('a) => 'a;
  let get_just_opt: p('a) => option('a);
  let map_just: ('a => 'b, p('a)) => p('b);
  let update_before_add: (int, p('a)) => p('a);
  let update_after_del: (int, p('a)) => p('a);
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type abbr('a) = Abbr.p('a);
[@deriving (show({ with_path: false }), sexp, yojson)]
type abbr_trees('a) = list(tree(abbr('a)));
/* The goal tree follows the last tree of the assignment even if staff
   add abbreviations. All other starter trees are numbered from the front. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type starter =
  | GoalTree(Util.Tree.pos)
  | EarlierTree(int, Util.Tree.pos);

type p('code) = {
  id: Haz3lcore.Id.t,
  title: string,
  module_name: string,
  prompt: string,
  max_points: int,
  prelude: 'code,
  setup: 'code,
  rule_set: Language.RuleImage.rule_set,
  trees: abbr_trees(deduction('code)),
}
[@deriving (show({ with_path: false }), sexp, yojson)]
and deduction('code) = {
  jdmt: 'code,
  [@sexp.option]
  starter: option(starter),
  rule: option(Language.RuleImage.t),
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type pos =
  | Prelude
  | Setup
  | Trees(int, Util.Tree.pos);
let root_of_pos: pos => Haz3lcore.Sort.t;
let zipper_of_code: (string, ~root: Haz3lcore.Sort.t) => Haz3lcore.Zipper.t;
let init: (~root: Haz3lcore.Sort.t) => Haz3lcore.Editor.Model.t;
let pos_after_add_premise: (~pos: pos, ~index: int) => pos;
let pos_after_del_premise: (p('a), ~pos: pos) => pos;
let pos_after_pop_premise: (~pos: pos) => pos;
let add_premise:
  (p(Haz3lcore.Editor.Model.t), ~pos: pos, ~index: int) =>
  p(Haz3lcore.Editor.Model.t);
let add_abbr:
  (p(Haz3lcore.Editor.Model.t), ~index: int) => p(Haz3lcore.Editor.Model.t);
let del_abbr: (p('a), ~index: int) => p('a);
let del_premise: (p('a), ~pos: pos) => p('a);
let pop_premise: (p('a), ~pos: pos) => p('a);
let push_premise:
  (p(Haz3lcore.Editor.Model.t), ~pos: pos) => p(Haz3lcore.Editor.Model.t);
let switch_rule:
  (
    p(Haz3lcore.Editor.Model.t),
    ~pos: pos,
    ~rule: option(Language.RuleImage.t)
  ) =>
  p(Haz3lcore.Editor.Model.t);
let switch_abbr: (p('a), ~pos: pos, ~index: option(Abbr.index)) => p('a);
let all_abbrs: pos => list(option(int));
[@deriving (show({ with_path: false }), sexp, yojson)]
type hint = string;
[@deriving (show({ with_path: false }), sexp, yojson)]
type spec = p(Haz3lcore.Zipper.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type transitionary_spec = p(string);
let farthest_pos: (pos, p('a)) => pos;
let map: (p('a), 'a => 'b) => p('b);
let mapi: (~assign_starters: bool=?, p('a), (pos, 'a) => 'b) => p('b);
[@deriving (show({ with_path: false }), sexp, yojson)]
type eds = p(Haz3lcore.Editor.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type state = {eds};
let main_editor_of_state: (~selection: pos, p('a)) => 'a;
let put_main_editor: (~selection: pos, p('a), 'a) => p('a);
let update_title: (p('a), string) => p('a);
let update_module_name: (p('a), string) => p('a);
let update_prompt: (p('a), string) => p('a);
let editors: p('a) => list('a);
let positioned_editors: p('a) => list((pos, 'a));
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
  prelude: 'a,
  setup: 'a,
  trees: list(Util.Tree.p(option('a))),
};
let map_stitched: ((pos, 'a) => 'b, stitched('a)) => stitched('b);
/** `None` when `pos` names no cell. */
let get_stitched_opt: (pos, stitched('a)) => option('a);
let put_stitched: (pos, stitched('a), 'a) => stitched('a);
let term_of: Haz3lcore.Editor.t => Language.Exp.t;
let stitch_term: Core.Memo.fn(p(Haz3lcore.Editor.t), stitched(TermItem.t));
let key_for_statics: pos => string;
let pos_of_key: string => pos;
let export_module: state => string;
let export_doc_slide_module: eds => string;
let export_transitionary_module: ('a, state) => string;
let blank_spec: (~title: string, ~module_name: string) => spec;
[@deriving (show({ with_path: false }), sexp, yojson)]
type persistent_state = p(Haz3lcore.PersistentZipper.t);
let of_persistent: persistent_state => spec;
let transition: transitionary_spec => spec;
let is_editable:
  (~instructor_mode: bool, ~scratch_mode: bool=?, ~trees: list('a), pos) =>
  bool;

/* What is saved of an exercise. What only an instructor can edit is there only
   if it differs from the exercise's own (PersistentZipper.if_changed): the
   title and so on, the prelude, and the goal, which is the judgement at the
   root of the last tree. */
module Saved: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type deduction = {
    starter: option(starter),
    [@sexp.option]
    jdmt: option(Haz3lcore.PersistentZipper.t),
    rule: option(Language.RuleImage.t),
  };
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    [@sexp.option]
    title: option(string),
    [@sexp.option]
    module_name: option(string),
    [@sexp.option]
    prompt: option(string),
    [@sexp.option]
    prelude: option(Haz3lcore.PersistentZipper.t),
    [@sexp.option]
    setup: option(Haz3lcore.PersistentZipper.t),
    [@sexp.option]
    rule_set: option(Language.RuleImage.rule_set),
    trees: abbr_trees(deduction),
  };
};
let persist: (eds, ~spec: spec) => Saved.t;
/* What a student's export holds: nothing only an instructor can edit. */
let students_part: Saved.t => Saved.t;
let unpersist: (Saved.t, ~spec: spec) => spec;
