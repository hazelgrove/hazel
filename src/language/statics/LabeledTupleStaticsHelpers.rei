module Map = StaticsBase.Map;
module Info = StaticsBase.Info;
/* The first label a tuple has of each name: a later one of the same name repeats
   it, and is the one marked */
type first_labels;
let no_labels: first_labels;
let first_labels: list(TupleEntry.t('e)) => first_labels;
/* How many of a tuple's entries repeat no label */
let count_distinct: list(TupleEntry.t('e)) => int;
/* The labels a tuple may have, in the order of its type and as a set */
type expected_labels = {
  names: list(string),
  set: String.Set.t,
};
/* The error on a tuple entry's label, if it has one that can be seen only
   from its tuple: the analyzed type lacks it, or it repeats one of the tuple's
   `first_labels` */
let check_label:
  (
    ~expected_labels: option(expected_labels),
    ~first_labels: first_labels,
    Label.t
  ) =>
  list(Mark.t);
/* The known labels of the product [ana], if it is one */
let labels_of_ana: (Ctx.t, Typ.t) => option(list(string));
/* Whether [ana] is a product that says of some entry which label it has, or with
   `_` that it has none */
let asks_for_labels: (Ctx.t, Typ.t) => bool;
/* The labels a tuple with these entries, analyzed against [ana], may have, if
   they are known; None when an open entry of [ana] may take them, or [ana] is
   not a product. A single entry may have none where no tuple is expected. */
let expected_labels_of_ana:
  (Ctx.t, Typ.t, list(TupleEntry.t('e))) => option(expected_labels);
/* Whether no tuple is of the type. A type not known yet may still turn out to
   be a tuple type. */
let is_no_tuple: (Ctx.t, Typ.t) => bool;

/* The field of a tuple type with one labeled field, and its label and type:
   what a lone value is lifted into. None for any other type, a recursive one
   that unrolls to such a tuple included. */
let sole_labeled_field:
  (Ctx.t, Typ.t) => option((TupleEntry.t(Typ.t), LabeledTuple.label, Typ.t));
/* Whether a tuple whose only entry is of type `entry` has the wrong label for
   a tuple type whose only field is of type `field`, rather than being that
   field's value with its label left out */
let mislabels_sole_field: (Ctx.t, ~field: Typ.t, TupleEntry.t(Typ.t)) => bool;
/* The entries of a tuple literal; None for any other expression, also for one in
   parentheses */
let literal_entries: Exp.t => option(list(TupleEntry.t(Exp.t)));
/* The branches of an if or a case, the end of a let, and any other part of an
   expression that gives its value and is of its type */
let value_positions: Exp.t => list(Exp.t);
/* The entries of a tuple literal with labels of its own, also in parentheses.
   Where a tuple of one label is expected, it is not put into one, as any other
   expression may be. */
let labeled_literal: Exp.t => option(list(TupleEntry.t(Exp.t)));
/* The same for a tuple pattern with labels of its own */
let labeled_pattern: Pat.t => option(list(TupleEntry.t(Pat.t)));
/* Whether an expression is such a literal, or has one in a value position */
let gives_labeled_literal: Exp.t => bool;
/* The labels that are missing around such a literal for it to be of a type,
   outermost first, and the type expected within them. None if its own labels are
   wrong instead. */
let labels_missing_around:
  (Ctx.t, Typ.t, list(TupleEntry.t('e))) =>
  option((list(LabeledTuple.label), Typ.t));
let shape_mismatch_message:
  (~written_size: int=?, Ctx.t, ~ana: Typ.t, ~syn: Typ.t) => option(string);
/* Whether the labels a tuple repeats, marked themselves, already say why it
   does not fit `ana`, given how many entries are `written` and how many of
   them are `distinct`, those its type has */
let repeats_explain_misfit:
  (Ctx.t, ~ana: Typ.t, ~written: int, ~distinct: int) => bool;
type partial_application = {
  /* The arguments and deferrals, each with the field of the function it goes
     to: in the order written if all have names, and else in the function's.
     They have the labels they are inferred to have, but for what `left` says. */
  placed: list((TupleEntry.t(Typ.t), TupleEntry.t(Exp.t))),
  /* The type of the rest: the deferrals in the order written, each with its
     parameter's name. f(c=_, 2, _) of (a=Int, b=Int, c=Int) takes
     (c=Int, b=Int). */
  left: Typ.t,
  /* Whether it is a tuple of one label */
  is_labeled_alone: bool,
  /* Whether `left` cannot say where its entries go, so that the application is
     wrong: f(_=_, _, _, 5) of (a=Int, b=Int, Int, c=Int) has the first of them
     go to the third parameter. */
  is_out_of_order: bool,
};
/* The partial application of a function with these fields, where `ana` is
   expected. The rest has no labels where a function of arguments without labels
   is expected, unless they are needed to say where the arguments go. Nor have
   several deferrals without a label where one in the rest could move an argument
   given before, as c would move 2 from b to a in f(_, 2, _)(c=1, 3). */
let partial_application:
  (
    Ctx.t,
    ~ana: Typ.t,
    list(TupleEntry.t(Typ.t)),
    list(TupleEntry.t(Exp.t))
  ) =>
  partial_application;
/* Its elaboration, given those of the function and of the placed arguments */
let elab_partial_application:
  (
    Ctx.t,
    ~ana: Typ.t,
    ~annotation: IdTagged.IdTag.t,
    ~ty_out: Typ.t,
    partial_application,
    Exp.t,
    list(TupleEntry.t(Exp.t))
  ) =>
  Exp.t;
/* Match a tuple's entries with the tuple type it is expected to be: the
   entries as matched, with the labels they are inferred to have; their
   expected types; and whether the labels check_label marks are all that is
   wrong with the tuple */
let match_entries:
  (
    Ctx.t,
    ~expected_labels: option(expected_labels),
    Typ.t,
    list(TupleEntry.t('e))
  ) =>
  (
    list((option(string), TupleEntry.t('e))),
    list(TupleEntry.t(Typ.t)),
    bool,
  );
let apply_inferred_label_exp:
  (~inferred_label: option(string), Info.exp, Map.t) => (Info.exp, Map.t);
let apply_inferred_label_pat:
  (~inferred_label: option(string), Info.pat, Map.t) => (Info.pat, Map.t);
