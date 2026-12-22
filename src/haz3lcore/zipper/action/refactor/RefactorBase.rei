/* Shared term-surgery kit for the refactorings: secondary/slot machinery,
   id discipline, tree walking, and definition-line helpers. */
include (module type of RefactorNames);
let roundtrip_settings: ExpToSegment.Settings.t;
let needs_parens: Language.Exp.t => bool;
module Slot: {
  type t = {
    lead: list(Secondary.t),
    trail: list(Secondary.t),
  };
  let of_exp: Language.Exp.t => t;
  let lead_of: Language.Exp.t => t;
  let trail_of: Language.Exp.t => t;
  let drop: (t, Language.Exp.t) => Language.Exp.t;
  let give: (t, Language.Exp.t) => Language.Exp.t;
  let occupy:
    ((list(Secondary.t), list(Secondary.t)), Language.Exp.t) =>
    Language.Exp.t;
};
let strip_boundaries: Language.Exp.t => Language.Exp.t;
let strip_leading: Language.Exp.t => Language.Exp.t;
let strip_trailing: Language.Exp.t => Language.Exp.t;
let is_comment_piece: Secondary.t => bool;
let split_eol: list(Secondary.t) => (list(Secondary.t), list(Secondary.t));
let strip_boundaries_keep_comments: Language.Exp.t => Language.Exp.t;
let strip_leading_keep_comments: Language.Exp.t => Language.Exp.t;
let strip_trailing_keep_comments: Language.Exp.t => Language.Exp.t;
let boundary_comments: Language.Exp.t => list(Secondary.t);
let strip_comments: Language.Exp.t => Language.Exp.t;
let strip_leading_ws: Language.Exp.t => Language.Exp.t;
let space: unit => list(Secondary.t);
let sep_like: list(Secondary.t) => list(Secondary.t);
let newline: unit => list(Secondary.t);
let has_newline: list(Secondary.t) => bool;
let pad: Language.IdTagged.t('a) => Language.IdTagged.t('a);
let with_secondary:
  ((list(Secondary.t), list(Secondary.t)), Language.Exp.t) => Language.Exp.t;
let with_secondary_pat:
  ((list(Secondary.t), list(Secondary.t)), Language.Pat.t) => Language.Pat.t;
let with_secondary_typ:
  ((list(Secondary.t), list(Secondary.t)), Language.Typ.t) => Language.Typ.t;
let fresh:
  Language.Grammar.exp_term(Language.IdTagged.IdTag.t) => Language.Exp.t;
let fresh_pat:
  Language.Grammar.pat_term(Language.IdTagged.IdTag.t) => Language.Pat.t;
let id_origin: ref(Id.Map.t(Id.t));
let binder_redirect: ref(Id.Map.t(Id.t));
let fresh_from: Id.t => Id.t;
let refresh_typ_ids: Language.Typ.t => Language.Typ.t;
let fresh_typ:
  Language.Grammar.typ_term(Language.IdTagged.IdTag.t) => Language.Typ.t;
let typ_known: Language.Typ.t => bool;
let strip_typ_boundaries: Language.Typ.t => Language.Typ.t;
let pat_slot: Language.Pat.t => Slot.t;
let pat_slot_drop: (Slot.t, Language.Pat.t) => Language.Pat.t;
let pat_slot_give: (Slot.t, Language.Pat.t) => Language.Pat.t;
let pat_slot_lead: Language.Pat.t => Slot.t;
let typ_slot: Language.Typ.t => Slot.t;
let typ_slot_lead: Language.Typ.t => Slot.t;
let typ_slot_drop: (Slot.t, Language.Typ.t) => Language.Typ.t;
let typ_slot_give: (Slot.t, Language.Typ.t) => Language.Typ.t;
let inserted:
  (~parens: bool, ~keep_ids: bool=?, Language.Exp.t, Language.Exp.t) =>
  Language.Exp.t;
let used_names: Language.Exp.t => list(string);
let pick_placeholder:
  (~transform: string => string=?, list(string)) => string;
let fresh_name: Language.Exp.t => string;
let let_scopes:
  (Language.Pat.t, Language.Exp.t) => (list(string), list(string), bool);
let map_unshadowed:
  (
    ~skip: string,
    ~f_var: Language.Exp.t => option(Language.Exp.t),
    ~f_ap:
      (
        Language.Exp.t,
        Language.Exp.t,
        Language.Exp.t,
        Language.Exp.t => Language.Exp.t
      ) =>
      option(Language.Exp.t)
        =?,
    Language.Exp.t
  ) =>
  Language.Exp.t;
let rename_syntactic: (string, string, Language.Exp.t) => Language.Exp.t;
let refresh_ids: Language.Exp.t => Language.Exp.t;
let subst:
  (
    ~parens_for: Language.Exp.t => bool,
    ~avoid: list(string),
    ~used: ref(list(string)),
    ~first: ref(bool),
    string,
    Language.Exp.t,
    Language.Exp.t
  ) =>
  Language.Exp.t;
let refresh_pat_ids: Language.Pat.t => Language.Pat.t;
let dedupe_healed: ref(int);
let exp_subtree_ids: Language.Exp.t => list(Id.t);
let pat_subtree_ids: Language.Pat.t => list(Id.t);
let binder_of_occurrence:
  (~info_map: Language.Statics.Map.t, ~target: Id.t, Language.Exp.t) =>
  option(Id.t);
let reparses_same: Language.Exp.t => bool;
type impl = {
  label: string,
  tooltip: string,
  prepare:
    (~info_map: Language.Statics.Map.t, ~target: Id.t, Language.Exp.t) =>
    option((Language.Exp.t, Id.t)),
};
let rewrite_node:
  (
    ~hit: Language.Exp.t => bool,
    ~rewrite: Language.Exp.t => option((Language.Exp.t, Id.t)),
    Language.Exp.t
  ) =>
  option((Language.Exp.t, Id.t));
let hit_node: (Id.t, Language.Exp.t) => bool;
let hit_let: (Id.t, Language.Exp.t) => bool;
let hit_tyalias: (Id.t, Language.Exp.t) => bool;
let hit_def_line: (Id.t, Language.Exp.t) => bool;
let hit_fun: (Id.t, Language.Exp.t) => bool;
let find_hit:
  (~hit: Language.Exp.t => bool, Language.Exp.t) => option(Language.Exp.t);
let hit_match_pat: (Id.t, Language.Exp.t) => bool;
let rewrite_let:
  (
    ~parens_at: (Id.t, Language.Exp.t) => bool=?,
    ~target: Id.t,
    ~matches: (Language.Pat.t, Language.Exp.t, Language.Exp.t) => bool,
    ~rewrite:
      (Language.Pat.t, Language.Exp.t, Language.Exp.t) =>
      (Language.Exp.t, Id.t),
    Language.Exp.t
  ) =>
  option((Language.Exp.t, Id.t));
let find_path:
  (~hit: Language.Exp.t => bool, Language.Exp.t) =>
  option(list(Language.Exp.t));
let find_innermost:
  (~hit: Language.Exp.t => bool, Language.Exp.t) => option(Language.Exp.t);
let same_node: (Language.Exp.t, Language.Exp.t) => bool;
let replace_node:
  (~at: Id.t, ~with_: Language.Exp.t, Language.Exp.t) => Language.Exp.t;
let occurrences_of: (string, Language.Exp.t) => list(Language.Exp.t);
/* Not used anywhere at present */
let bounded_region: (Id.t, Language.Exp.t) => Language.Exp.t;
let typ_captured_by_use_at: (Id.t, Language.Exp.t, Language.Exp.t) => bool;
let rename_typ_var: (string, string, Language.Exp.t) => Language.Exp.t;
let mentions_typ_free: (string, Language.Exp.t) => bool;
let freshen_crossed_aliases:
  (~x: string, ~moved: Language.Exp.t, Language.Exp.t) => Language.Exp.t;
let copy_runs: list(Secondary.t) => list(Secondary.t);
let lowest_line: list(Language.Exp.t) => Language.Exp.t;
let crossed_rec_binders:
  (Language.Exp.t, list(Language.Exp.t)) => list(string);
let eq_defs: (Language.Exp.t, Language.Exp.t) => bool;
let resolution_of: Language.Info.t => option(option(Id.t));
let same_meaning_defs:
  (~info_map: Language.Statics.Map.t, Language.Exp.t, Language.Exp.t) => bool;
let binds_somewhere: (string, Language.Exp.t) => bool;
let typ_unknown: unit => Language.Typ.t;
type def_line =
  | LetLine(Language.Pat.t, Language.Exp.t)
  | TypeLine(Language.TPat.t, Language.Typ.t);
let def_line_of: Language.Exp.t => option((def_line, Language.Exp.t));
let def_line_rebuild: (Language.Exp.t, Language.Exp.t) => Language.Exp.t;
let line_exp_names: def_line => list(string);
let line_typ_names: def_line => list(string);
let line_material: def_line => Language.Exp.t;
let lines_swappable: (def_line, def_line) => bool;
let comment_rung_applies: (~up: bool, Language.Exp.t) => bool;
let comment_rung:
  (
    ~up: bool,
    ~program: Language.Exp.t,
    ~bottom: Language.Exp.t=?,
    Language.Exp.t
  ) =>
  option((Language.Exp.t, Id.t));
let block_swap_up:
  (
    ~program: Language.Exp.t,
    ~x: Language.Exp.t,
    ~top: Language.Exp.t,
    ~bottom: Language.Exp.t
  ) =>
  option((Language.Exp.t, Id.t));
let block_swap_down:
  (
    ~program: Language.Exp.t,
    ~top: Language.Exp.t,
    ~bottom: Language.Exp.t,
    ~y: Language.Exp.t
  ) =>
  option((Language.Exp.t, Id.t));
let fresh_names: (int, Language.Exp.t) => list(string);
let arrow_arity: Language.Typ.t => int;
let replace_typ_node:
  (~at: Id.t, ~with_: Language.Typ.t, Language.Exp.t) => Language.Exp.t;
let crossed_typ_binders:
  (Language.Exp.t, list(Language.Exp.t)) => list(string);
let line_depends_on: (def_line, def_line) => bool;
type dep_stop =
  | StopLine(Language.Exp.t, def_line)
  | StopCeiling(int, Language.Exp.t)
  | StopTop;
type dep_run = {
  block: list(Language.Exp.t),
  block_dls: list(def_line),
  stop: dep_stop,
};
let dep_run_walk: list(Language.Exp.t) => option(dep_run);
let sep_copy: list(Secondary.t) => list(Secondary.t);
let intro_sep: (~program: Language.Exp.t, ~at: Id.t) => list(Secondary.t);
