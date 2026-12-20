module Utils: {
  let exp_to_info:
    (Language.Exp.t, Language.Id.Map.t(Language.Statics.Info.t)) =>
    Language.Statics.Info.t;
  let exp_to_exp:
    (Language.Exp.t, Language.Id.Map.t(Language.Statics.Info.t)) =>
    Language.Statics.Info.exp;
  let pat_to_info:
    (Language.Pat.t, Language.Id.Map.t(Language.Statics.Info.t)) =>
    Language.Statics.Info.t;
  let pat_to_pat:
    (Language.Pat.t, Language.Id.Map.t(Language.Statics.Info.t)) =>
    Language.Statics.Info.pat;
  let tpat_to_info:
    (Language.TPat.t, Language.Id.Map.t(Language.Statics.Info.t)) =>
    Language.Statics.Info.t;
  let tpat_to_tpat:
    (Language.TPat.t, Language.Id.Map.t(Language.Statics.Info.t)) =>
    Language.Statics.Info.tpat;
  let typ_to_info:
    (Language.Typ.t, Language.Id.Map.t(Language.Statics.Info.t)) =>
    Language.Statics.Info.t;
  let typ_to_typ:
    (Language.Typ.t, Language.Id.Map.t(Language.Statics.Info.t)) =>
    Language.Statics.Info.typ;
  let child_expressions_of_exp:
    Language.TermBase.exp_t => list(Language.TermBase.exp_t);
  let top_level_term_of:
    (
      ~start_point: Language.Statics.Info.t,
      ~info_map: Language.Id.Map.t(Language.Statics.Info.t)
    ) =>
    option(Language.Statics.Info.t);
  let get_oldest_ancestor:
    (Language.Statics.Info.t, Language.Id.Map.t(Language.Statics.Info.t)) =>
    Language.Statics.Info.t;
};
module Namer: {
  let mk_name_from_pat:
    Language.Grammar.pat_t(Language.IdTagged.IdTag.t) => Language.Var.t;
  let mk_name_from_tpat: Language.TermBase.tpat_t => string;
  let mk_name_from_mpat: Language.MPat.t => Language.Var.t;
  let mk_name: Language.Statics.Info.t => string;
};
module MoveOffWhitespaceHelper: {
  let is_on_whitespace: Zipper.t => bool;
  let move_to_non_whitespace:
    (Zipper.t, Util.Direction.t) => option(Zipper.t);
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type node = HighLevelNodeMapModel.node;
[@deriving (show({ with_path: false }), sexp, yojson)]
type t = HighLevelNodeMapModel.t;
let id_of: node => Util.Id.t;
let find: (t, Language.Id.t) => HighLevelNodeMapModel.node;
let id_to_name: (t, Language.Id.t) => string;
let parent_of: (t, node) => option(node);
let children_of: (t, node) => list(node);
let descendants_of: (t, node) => list(list(Language.Id.t));
let siblings_of: (t, node) => list(node);
let next_sibling_of: node => option(Language.Id.t);
let prev_sibling_of: node => option(Language.Id.t);
let gather_top_level: t => list(Language.Id.t);
let path_to_id_opt: (t, string) => option(Language.Id.t);
let path_to_syntax_projector_target_id_opt:
  (t, string) => option(Language.Id.t);
let closest_valid_path_to_ill_path: (t, string) => string;
let path_to_id: (t, string) => Language.Id.t;
let path_to_node: (t, string) => node;
let node_of_cursor:
  (t, Zipper.t, Language.Id.Map.t(Language.Statics.Info.t)) => node;
let build:
  (Zipper.t, Language.Id.Map.t(Language.Statics.Info.t)) => option(t);
module Public: {
  let build:
    (Zipper.t, Language.Id.Map.t(Language.Statics.Info.t)) => option(t);
  let id_of: node => Util.Id.t;
  let path_to_id: (t, string) => Language.Id.t;
  let path_to_id_opt: (t, string) => option(Language.Id.t);
  let path_to_syntax_projector_target_id_opt:
    (t, string) => option(Language.Id.t);
  let path_to_node: (t, string) => node;
  let node_of_cursor:
    (t, Zipper.t, Language.Id.Map.t(Language.Statics.Info.t)) => node;
};
