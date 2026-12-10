let mk_space: Util.Id.t => Language.Secondary.t;
let mk_newline: Util.Id.t => Language.Secondary.t;
let secondary_to_segment: list(Language.Secondary.t) => Segment.t;
module Settings: {
  type secondary_handling =
    | PreserveExact
    | AutoFormat;
  type parenthesization =
    | Defensive
    | Structural;
  type label_format =
    | QuoteWhenNecessary
    | AlwaysQuote;
  type t = {
    secondary: secondary_handling,
    parenthesization,
    label_format,
    inline: bool,
    fold_case_clauses: bool,
    fold_fn_bodies: [
      | `Fold
      | `NoFold
      | `Text
    ],
    project_tables: bool,
    hide_fixpoints: bool,
    show_filters: bool,
    show_ascriptions: bool,
    show_unknown_as_hole: bool,
    use_literal_lexemes: bool,
    hole_tiles: bool,
  };
  let of_core:
    (
      ~inline: bool,
      ~fold_fn_bodies:
        [
          | `Fold
          | `NoFold
          | `Text
        ]
          =?,
      Language.CoreSettings.t
    ) =>
    t;
  let editable: (~inline: bool) => t;
};
let wrap_with_secondary:
  (
    ~secondary: Settings.secondary_handling,
    Language.IdTagged.t('a),
    Segment.t
  ) =>
  Segment.t;
let hole_lexeme: Language.IdTagged.IdTag.t => option(string);
let op_lexeme: Language.IdTagged.IdTag.t => option(string);
let op_tile_with:
  (
    ~shape_filter: Mold.t => bool,
    ~fallback: (Form.t, Language.Sort.t),
    Util.Id.t,
    Sort.t,
    Language.Token.t
  ) =>
  Piece.t;
let op_tile: (Util.Id.t, Language.Sort.t, Token.t) => Piece.t;
let pre_op_tile: (Util.Id.t, Sort.t, Language.Token.t) => Piece.t;
let quoted_label_lexeme:
  (~settings: Settings.t, Language.IdTagged.IdTag.t, string) => string;
let atom_lexeme:
  (~settings: Settings.t, Language.IdTagged.IdTag.t, Language.Atom.t) => string;
let external_precedence: Language.Exp.t => Precedence.t;
let external_precedence_pat: Language.Pat.t => Precedence.t;
let external_precedence_typ: Language.Typ.t => Precedence.t;
let paren_at:
  (
    ~parenthesization: Settings.parenthesization,
    Precedence.t,
    Language.Exp.t
  ) =>
  Language.Exp.t;
let paren_assoc_at:
  (
    ~parenthesization: Settings.parenthesization,
    Precedence.t,
    Language.Exp.t
  ) =>
  Language.Exp.t;
let paren_pat_at:
  (
    ~parenthesization: Settings.parenthesization,
    Precedence.t,
    Language.Pat.t
  ) =>
  Language.Pat.t;
let paren_pat_assoc_at:
  (
    ~parenthesization: Settings.parenthesization,
    Precedence.t,
    Language.Pat.t
  ) =>
  Language.Pat.t;
let paren_typ_at:
  (
    ~parenthesization: Settings.parenthesization,
    Precedence.t,
    Language.Typ.t
  ) =>
  Language.Typ.t;
let paren_typ_assoc_at:
  (
    ~parenthesization: Settings.parenthesization,
    Precedence.t,
    Language.Typ.t
  ) =>
  Language.Typ.t;
let parenthesize:
  (
    ~parenthesization: Settings.parenthesization,
    ~show_filters: bool,
    ~show_ascriptions: bool,
    ~already_paren: bool=?,
    Language.Exp.t
  ) =>
  Language.Exp.t;
let parenthesize_pat:
  (
    ~parenthesization: Settings.parenthesization,
    ~show_filters: bool,
    ~show_ascriptions: bool,
    ~already_paren: bool=?,
    Language.Pat.t
  ) =>
  Language.Pat.t;
let parenthesize_typ:
  (
    ~parenthesization: Settings.parenthesization,
    ~show_filters: bool,
    ~show_ascriptions: bool,
    ~already_paren: bool=?,
    Language.Typ.t
  ) =>
  Language.Typ.t;
let parenthesize_tpat:
  (
    ~parenthesization: Settings.parenthesization,
    ~show_filters: bool,
    ~show_ascriptions: bool,
    Language.TPat.t
  ) =>
  Language.TPat.t;
let parenthesize_rul:
  (
    ~parenthesization: Settings.parenthesization,
    ~show_ascriptions: bool,
    ~show_filters: bool,
    Language.Rul.t
  ) =>
  Language.Rul.t;
let parenthesize_any:
  (
    ~parenthesization: Settings.parenthesization,
    ~already_paren: bool=?,
    ~show_filters: bool,
    ~show_ascriptions: bool,
    Language.Grammar.any_t(Language.IdTagged.IdTag.t)
  ) =>
  Language.Any.t;
let should_add_space: (string, string) => bool;
let text_to_pretty:
  (Util.Id.t, Sort.t, Language.Token.t) => PrettySegment.pretty;
let invalid_to_pretty:
  (Util.Id.t, Sort.t, Language.Token.t) => PrettySegment.pretty;
let mk_form:
  (
    ~secondary: Settings.secondary_handling,
    ~sort: Language.Sort.t,
    Form.family,
    Util.Id.t,
    list(Base.segment)
  ) =>
  Piece.t;
let list_append: (list('a), list('a)) => list('a);
let concat_segment:
  (~secondary: Settings.secondary_handling, Segment.t, Segment.t) => Segment.t;
let (@): (Segment.t, Segment.t) => Segment.t;
let fold_if: (bool, Base.segment) => Base.segment;
let fold_fun_if:
  (
    [<
      | `Fold
      | `NoFold
      | `Text
    ],
    string,
    Base.segment,
    Language.Grammar.exp_t(Language.IdTagged.IdTag.t)
  ) =>
  PrettySegment.pretty;
let project_table_if: (bool, Base.piece) => list(Base.piece);
let drv_exp_to_pretty:
  (~settings: Settings.t, Language.Drv.Exp.t, ~sort: Language.DrvSort.t) =>
  PrettySegment.pretty;
let drv_pat_to_pretty:
  (~settings: Settings.t, Language.Drv.Pat.t) => PrettySegment.pretty;
let drv_typ_to_pretty:
  (~settings: Settings.t, Language.Drv.Typ.t) => PrettySegment.pretty;
let drv_tpat_to_pretty:
  (~settings: Settings.t, Language.Drv.TPat.t) => PrettySegment.pretty;
let drv_type_hole_to_pretty:
  (~settings: Settings.t, Language.DrvTermBase.type_hole) =>
  PrettySegment.pretty;
let drv_to_pretty:
  (~settings: Settings.t, Language.Drv.Any.t, ~sort: Language.DrvSort.t) =>
  PrettySegment.pretty;
let drv_formula_to_pretty:
  (Language.RuleFormula.t('a), Language.DrvSort.t) => PrettySegment.pretty;
let exp_to_pretty:
  (~settings: Settings.t, Language.Exp.t) => PrettySegment.pretty;
let mpat_to_seg: (~settings: Settings.t, Language.MPat.t) => Segment.t;
let pat_to_pretty:
  (~settings: Settings.t, Language.Pat.t) => PrettySegment.pretty;
let typ_to_pretty:
  (~settings: Settings.t, Language.Typ.t) => PrettySegment.pretty;
let tpat_to_pretty:
  (~settings: Settings.t, Language.TPat.t) => PrettySegment.pretty;
let mod_to_pretty:
  (~settings: Settings.t, Language.Mod.t) => PrettySegment.pretty;
let sig_to_pretty:
  (~settings: Settings.t, Language.Sig.t) => PrettySegment.pretty;
let mpat_to_pretty:
  (~settings: Settings.t, Language.MPat.t) => PrettySegment.pretty;
let any_to_pretty:
  (~settings: Settings.t, Language.Any.t) => PrettySegment.pretty;
let rul_to_pretty:
  (~settings: Settings.t, Language.Rul.t) => PrettySegment.pretty;
let label_to_pretty:
  (
    ~label_format: Settings.label_format,
    ~label_only_position: bool,
    ~lexeme: option(string)=?,
    Language.Sort.t,
    string,
    Language.Id.t
  ) =>
  PrettySegment.pretty;
let collect_shard_masks:
  Language.Any.t => Language.Id.Map.t(Language.IdTagged.IdTag.incomplete_mask);
let strip_synthesized_shards:
  (
    Language.Id.Map.t(Language.IdTagged.IdTag.incomplete_mask),
    Base.segment
  ) =>
  Segment.t;
let strip_if_incomplete: (Language.Any.t, Segment.t) => Segment.t;
let uniquify_repeated_tiles: Segment.t => Segment.t;
let exp_to_segment:
  (~already_paren: bool=?, ~settings: Settings.t, Language.Exp.t) => Segment.t;
let any_to_segment:
  (~already_paren: bool=?, ~settings: Settings.t, Language.Any.t) => Segment.t;
