[@deriving (show({with_path: false}), sexp, yojson)]
type tree('a) = Util.Tree.p('a);
module Abbr: {
  type p('a) =
    | Just('a)
    | Abbr(option(index))
  [@deriving (show({with_path: false}), sexp, yojson)]
  and index = int;
  let get_just: p('a) => 'a;
  let get_just_opt: p('a) => option('a);
  let map_just: ('a => 'b, p('a)) => p('b);
  let update_before_add: (int, p('a)) => p('a);
  let update_after_del: (int, p('a)) => p('a);
};
[@deriving (show({with_path: false}), sexp, yojson)]
type abbr('a) = Abbr.p('a);
[@deriving (show({with_path: false}), sexp, yojson)]
type abbr_trees('a) = list(tree(abbr('a)));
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
[@deriving (show({with_path: false}), sexp, yojson)]
and deduction('code) = {
  jdmt: 'code,
  rule: option(Language.RuleImage.t),
};
let map_jdmt: ('a => 'b, Abbr.p(deduction('a))) => Abbr.p(deduction('b));
[@deriving (show({with_path: false}), sexp, yojson)]
type pos =
  | Prelude
  | Setup
  | Trees(int, Util.Tree.pos);
let root_of_pos: pos => Haz3lcore.Sort.t;
let zipper_of_code: (string, ~root: Haz3lcore.Sort.t) => Haz3lcore.Zipper.t;
let init: (~root: Haz3lcore.Sort.t) => Haz3lcore.Editor.Model.t;
let get_trees_pos: pos => (int, Util.Tree.pos);
let blank_deduction:
  (~pos: pos) => abbr(deduction(Haz3lcore.Editor.Model.t));
let add_premise:
  (p(Haz3lcore.Editor.Model.t), ~pos: pos, ~index: int) =>
  p(Haz3lcore.Editor.Model.t);
let del_premise_internal: (p('a), ~pos: pos) => p('a);
let add_abbr:
  (p(Haz3lcore.Editor.Model.t), ~index: int) => p(Haz3lcore.Editor.Model.t);
let del_abbr: (p('a), ~index: int) => p('a);
let del_premise: (p('a), ~pos: pos) => p('a);
let pop_premise: (p('a), ~pos: pos) => p('a);
let push_premise: (p('a), ~pos: pos) => p('a);
let switch_rule:
  (
    p(Haz3lcore.Editor.Model.t),
    ~pos: pos,
    ~rule: option(Language.RuleImage.t)
  ) =>
  p(Haz3lcore.Editor.Model.t);
let switch_abbr: (p('a), ~pos: pos, ~index: option(Abbr.index)) => p('a);
let with_none: list('a) => list(option('a));
let all_abbrs: pos => list(option(int));
[@deriving (show({with_path: false}), sexp, yojson)]
type hint = string;
[@deriving (show({with_path: false}), sexp, yojson)]
type spec = p(Haz3lcore.Zipper.t);
[@deriving (show({with_path: false}), sexp, yojson)]
type transitionary_spec = p(string);
let farthest_pos: (pos, p('a)) => pos;
let map: (p('a), 'a => 'b) => p('b);
let mapi: (p('a), (pos, 'a) => 'b) => p('b);
[@deriving (show({with_path: false}), sexp, yojson)]
type eds = p(Haz3lcore.Editor.t);
[@deriving (show({with_path: false}), sexp, yojson)]
type state = {eds};
let main_editor_of_state: (~selection: pos, p('a)) => 'a;
let put_main_editor: (~selection: pos, p('a), 'a) => p('a);
let update_title: (p('a), string) => p('a);
let update_module_name: (p('a), string) => p('a);
let update_prompt: (p('a), string) => p('a);
let editors: p('a) => list('a);
let editor_positions: p('a) => list(pos);
let positioned_editors: p('a) => list((pos, 'a));
let transition: transitionary_spec => spec;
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
  prelude: 'a,
  setup: 'a,
  trees: list(Util.Tree.p(option('a))),
};
let map_stitched: ((pos, 'a) => 'b, stitched('a)) => stitched('b);
let get_stitched: (pos, stitched('a)) => 'a;
let put_stitched: (pos, stitched('a), 'a) => stitched('a);
let wrap: (Language.Exp.t, Haz3lcore.Editor.t) => TermItem.t;
let term_of: Haz3lcore.Editor.t => Language.Exp.t;
let stitch_term: Core.Memo.fn(p(Haz3lcore.Editor.t), stitched(TermItem.t));
let prelude_key: string;
let setup_key: string;
let trees_key: (int, Util.Tree.pos) => string;
let key_for_statics: pos => string;
let pos_of_key: string => pos;
let editor_pp: (Format.formatter, Haz3lcore.Editor.t) => unit;
let export_module: state => string;
let export_doc_slide_module: eds => string;
let transitionary_editor_pp: (Format.formatter, Haz3lcore.Editor.t) => unit;
let export_transitionary_module: ('a, state) => string;
let blank_spec: (~title: string, ~module_name: string) => spec;
[@deriving (show({with_path: false}), sexp, yojson)]
type persistent_state = p(Haz3lcore.PersistentZipper.t);
let of_persistent: persistent_state => spec;
