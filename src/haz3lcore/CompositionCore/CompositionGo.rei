type node_map = HighLevelNodeMap.t;
type node = HighLevelNodeMap.node;
module Local: {
  type inner_term =
    | Pat
    | Def
    | Body
    | TypeAnn;
  module Utils: {
    let get_inner_term_id: (inner_term, node) => Language.Id.t;
    let is_module_member: node => bool;
    let member_body_error: string => Core._result('a, Action.Failure.t);
  };
  let segment_of_term:
    (Zipper.t, option(Language.Id.t), CachedSyntax.t) => option(Segment.t);
  let get_diff:
    (
      Zipper.t,
      Zipper.t,
      Action.Structural.t,
      Zipper.t => Language.StaticsBase.Map.t,
      ~old_syntax: CachedSyntax.t,
      ~new_syntax: CachedSyntax.t
    ) =>
    option((Segment.t, option(Segment.t)));
  module PerformUtils: {
    let edit_action_to_static_error_scrutiny:
      (~edit_action: Action.Structural.t) => (bool, bool, bool);
    let static_error_check:
      (
        ~edit_action: Action.Structural.t,
        ~initial_node: option(node),
        ~initial_info_map: Language.Id.Map.t(Language.Info.t),
        ~new_node: node,
        ~new_info_map: Language.Id.Map.t(Language.Info.t)
      ) =>
      option(string);
    let pad_fusing_edges: (Zipper.t, Segment.t) => Segment.t;
    let is_linebreak: Piece.t => bool;
    let is_binding_tile: Piece.t => bool;
    let linebreak: unit => Piece.piece;
    let normalize_runs:
      (~before: list(Piece.t)=?, ~module_body: bool=?, Segment.t) =>
      list(Piece.t);
    let normalize_top_level_whitespace:
      (~before: list(Piece.t)=?, Segment.t) => Segment.t;
    let is_semi: Piece.t => bool;
    let is_space: Piece.t => bool;
    let is_mod_body: Tile.t => bool;
    let clean_member_separators:
      (~before: list(Piece.t)=?, Segment.t) => Segment.t;
    let normalize_member_whitespace:
      (~before: list(Piece.t)=?, Segment.t) => Segment.t;
    let normalize_module_bodies:
      (~before: Segment.t=?, Segment.t) => Segment.t;
    let normalize_top_level: (~before: Zipper.t=?, Zipper.t) => Zipper.t;
    let reserved_words: list(Language.Token.t);
    let identifier_words: string => list(string);
    let find_reserved_binder: string => option(string);
    let reserved_word_note: string => string;
    let max_chunk_chars: int;
    let parse_hint: unit => string;
    let ws_secondaries: string => Segment.t;
    let edge_ws: string => (string, string);
    let split_separators:
      string => (option(string), string, option(string));
    let reserved_binder_garbage: (string, Piece.segment) => option(string);
    let introduce:
      (
        ~root: Language.Sort.t=?,
        ~splice_root: Language.Sort.t=?,
        ~fast: bool=?,
        ~keep_edge_ws: bool=?,
        Zipper.t,
        string
      ) =>
      Core.result(Zipper.t, Action.Failure.t);
    let introduce_slow:
      (
        ~root: Language.Sort.t,
        ~splice_root: Language.Sort.t=?,
        Zipper.t,
        string
      ) =>
      Core.result(Zipper.t, Action.Failure.t);
    let destruct:
      (~defs_exclude_bodies: bool, Zipper.t, Language.Id.t, CachedSyntax.t) =>
      Core._result(Zipper.t, Action.Failure.t);
    let overwrite_term:
      (
        ~root: Language.Sort.t=?,
        Zipper.t,
        Language.Id.t,
        string,
        bool,
        CachedSyntax.t
      ) =>
      Core.result(Zipper.t, Action.Failure.t);
    let split_members: string => list(string);
    let insert_member:
      (
        ~root: Language.Sort.t=?,
        ~fast: bool=?,
        Zipper.t,
        Language.Id.t,
        string,
        Util.Direction.t,
        CachedSyntax.t
      ) =>
      Core._result(Zipper.t, Action.Failure.t);
    let insert_term:
      (Zipper.t, Language.Id.t, string, Util.Direction.t, CachedSyntax.t) =>
      Core.result(Zipper.t, Action.Failure.t);
  };
  let edit_dispatch:
    (
      ~e: Action.Structural.t,
      ~initial_z: Zipper.t,
      ~initial_node_map: node_map,
      ~initial_info_map: Language.Id.Map.t(Language.Info.t),
      ~syntax: CachedSyntax.t,
      ~mk_statics: Zipper.t => Language.StaticsBase.Map.t
    ) =>
    Core.result((Zipper.t, option(string)), Action.Failure.t);
  let read_dispatch:
    (
      ~action: CompositionActions.read_action,
      ~z: Zipper.t,
      ~info_map: Language.StaticsBase.Map.t,
      ~syntax: CachedSyntax.t
    ) =>
    Core.result(string, Action.Failure.t);
  let composition_dispatch:
    (
      ~initial_info_map: option(Language.StaticsBase.Map.t)=?,
      Action.Structural.t,
      CachedSyntax.t,
      Zipper.t,
      Zipper.t => Language.StaticsBase.Map.t
    ) =>
    Core.result((Zipper.t, option(string)), Action.Failure.t);
  let go:
    (
      ~mk_statics: Zipper.t => Language.StaticsBase.Map.t,
      ~initial_info_map: option(Language.StaticsBase.Map.t),
      ~syntax: CachedSyntax.t,
      ~z: Zipper.t,
      ~a: Action.Structural.t
    ) =>
    Core.result((Zipper.t, option(string)), Action.Failure.t);
};
module Public: {
  let mk_statics_with:
    (Language.CoreSettings.t, Zipper.t) => Language.Statics.Map.t;
  let mk_statics: Zipper.t => Language.StaticsBase.Map.t;
  let last_warning: ref(option(string));
  let go:
    (~syntax: CachedSyntax.t, ~z: Zipper.t, ~a: Action.Structural.t) =>
    Core.result(Zipper.t, Action.Failure.t);
  let go_with_editor_statics:
    (
      ~settings: Language.CoreSettings.t,
      ~initial: CachedStatics.t,
      ~syntax: CachedSyntax.t,
      ~z: Zipper.t,
      ~a: Action.Structural.t
    ) =>
    Core.result(Zipper.t, Action.Failure.t);
  let read_dispatch:
    (~action: CompositionActions.read_action, ~z: Zipper.t) =>
    Core.result(string, Action.Failure.t);
};
