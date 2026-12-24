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
let parenthesize_typ:
  (
    ~parenthesization: Settings.parenthesization,
    ~show_filters: bool,
    ~show_ascriptions: bool,
    ~already_paren: bool=?,
    Language.Typ.t
  ) =>
  Language.Typ.t;
let (@): (Segment.t, Segment.t) => Segment.t;
module ProjectorHooks: {
  type t = {
    init_or_noop:
      (ProjectorCore.Kind.t, Base.segment, Language.Any.t) => Base.segment,
    init_or_noop_from_str:
      (ProjectorCore.Kind.t, Base.segment, Language.Any.t, string) =>
      Base.segment,
  };
  let registered: ref(option(t));
  let register: t => unit;
  let init_or_noop:
    (ProjectorCore.Kind.t, Base.segment, Language.Any.t) => Base.segment;
  let init_or_noop_from_str:
    (ProjectorCore.Kind.t, Base.segment, Language.Any.t, string) =>
    Base.segment;
};
let drv_exp_to_pretty:
  (~settings: Settings.t, Language.Drv.Exp.t, ~sort: Language.DrvSort.t) =>
  PrettySegment.pretty;
let drv_pat_to_pretty:
  (~settings: Settings.t, Language.Drv.Pat.t) => PrettySegment.pretty;
let drv_typ_to_pretty:
  (~settings: Settings.t, Language.Drv.Typ.t) => PrettySegment.pretty;
let drv_tpat_to_pretty:
  (~settings: Settings.t, Language.Drv.TPat.t) => PrettySegment.pretty;
let drv_formula_to_pretty:
  (Language.RuleFormula.t('a), Language.DrvSort.t) => PrettySegment.pretty;
let exp_to_pretty:
  (~settings: Settings.t, Language.Exp.t) => PrettySegment.pretty;
let pat_to_pretty:
  (~settings: Settings.t, Language.Pat.t) => PrettySegment.pretty;
let typ_to_pretty:
  (~settings: Settings.t, Language.Typ.t) => PrettySegment.pretty;
let any_to_pretty:
  (~settings: Settings.t, Language.Any.t) => PrettySegment.pretty;
let strip_if_incomplete: (Language.Any.t, Segment.t) => Segment.t;
let uniquify_repeated_tiles: Segment.t => Segment.t;
let exp_to_segment:
  (~already_paren: bool=?, ~settings: Settings.t, Language.Exp.t) => Segment.t;
let any_to_segment:
  (~already_paren: bool=?, ~settings: Settings.t, Language.Any.t) => Segment.t;
let any_to_projector_segment:
  (
    ~already_paren: bool=?,
    ~settings: Settings.t,
    ~original_syntax: Segment.t,
    ~preserve_splices: bool,
    Language.Any.t
  ) =>
  Segment.t;
let collect_shard_masks:
  Language.Any.t => Util.Id.Map.t(Language.IdTagged.IdTag.incomplete_mask);
/* Whether a space goes between adjacent tokens [s1] and [s2] when printing. */
let should_add_space: (string, string) => bool;
