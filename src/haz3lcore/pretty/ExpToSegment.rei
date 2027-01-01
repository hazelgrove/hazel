module Settings: {
  type secondary_handling =
    | PreserveExact
    | AutoFormat;
  type parenthesization =
    | Defensive
    | Structural
    | Tuples;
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
    show_implicit_quantifiers: bool,
    cut_types: bool,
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
/* Whether a space goes between two tokens that are printed next to each other;
   [left_sort] is the sort of the form that the first opens. */
let should_add_space: (~left_sort: Language.Sort.t=?, string, string) => bool;
/* Whether a float negation can be written with a unary minus. */
let is_float_by_form: Language.Exp.t => bool;
/* The term left visible before adding grouping parentheses. */
let displayed:
  (~ctx: Language.Ctx.t=?, ~settings: Settings.t, Language.Any.t) =>
  Language.Any.t;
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
    ~in_signature: bool=?,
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
let (@): (Segment.t, Segment.t) => Segment.t;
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
/* Remove the fixpoint of a recursive let before grouping its binders. */
let hide_matching_fixpoint: Language.Exp.t => Language.Exp.t;
/* A function's name as shown with fixpoints hidden: `f` for `f+`, and
   `f@<Int>` for `f+@<Int>`. */
let without_fixpoint_mark: string => string;
/* Takes a printed term's pieces to the text it stands for: without the
   delimiters it was read as missing, and with the molds that text has.
   [written] is the term before parentheses were added to it. */
let finish:
  (
    ~settings: Settings.t,
    ~written: Language.Any.t=?,
    Language.Any.t,
    Segment.t
  ) =>
  Segment.t;
let uniquify_repeated_pieces: Segment.t => Segment.t;
/* As an editor needs it, with a hole for every missing operand */
let with_operand_holes: Segment.t => Segment.t;

/* The builtins are in scope even away from the program. A sample
   is read at its source site, a result below the last declaration. */
let in_scope_everywhere: Language.Ctx.t;
let context_at: (Language.Id.t, Language.Statics.Map.t) => Language.Ctx.t;
let result_context: (Language.Exp.t, Language.Statics.Map.t) => Language.Ctx.t;

/* [ctx], what is in scope where the term is shown, says what the types in it
   that were written out are called there (Naming). It has no default, so that
   who knows of a scope does not forget it. */
let exp_to_segment:
  (
    ~already_paren: bool=?,
    ~settings: Settings.t,
    ~ctx: Language.Ctx.t,
    Language.Exp.t
  ) =>
  Segment.t;
/* The term whose forms exp_to_segment prints one for one: with the
   parentheses it adds, and without what it leaves out. Printing it again, or
   a part of it, gives the same text. */
let printed_term:
  (
    ~already_paren: bool=?,
    ~settings: Settings.t,
    ~ctx: Language.Ctx.t,
    Language.Exp.t
  ) =>
  Language.Exp.t;
/* The segment of a term as it was read from text: its types are written as they
   are, and there are no others to find names for. */
let read_exp_to_segment: Language.Exp.t => Segment.t;
let any_to_segment:
  (
    ~already_paren: bool=?,
    ~settings: Settings.t,
    ~ctx: Language.Ctx.t,
    Language.Any.t
  ) =>
  Segment.t;
let collect_shard_masks:
  Language.Any.t => Util.Id.Map.t(Language.IdTagged.IdTag.incomplete_mask);
/* How often a type was searched for the operators open at its end: the work of
   parenthesizing it, for tests. */
let types_searched: ref(int);
/* How many holes the precedence check inspected. */
let holes_searched: ref(int);
