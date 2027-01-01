module Map = StaticsBase.Map;
module Info = StaticsBase.Info;
/* How many entries a tuple has if those with the same label count as one */
let count_distinct: list(TupleEntry.t('e)) => int;
/* The labels a tuple may have, in the order of its type and as a set */
type expected_labels = {
  names: list(string),
  set: String.Set.t,
};
/* The error on a tuple entry's label, if it has one that can be seen only
   from its tuple: the analyzed type lacks it, or it `is_repeated`, as
   TupleEntry.has_repeated_label says. Each entry with a repeated label has the
   error, the first too, as none of them has the label's place. */
let check_label:
  (~expected_labels: option(expected_labels), ~is_repeated: bool, Label.t) =>
  list(Mark.t);
/* The known labels of the product [ana], if it is one */
let labels_of_ana: (Ctx.t, Typ.t) => option(list(string));
/* Whether [ana] says of an entry of some tuple in it which label it has, or that
   it has none: its own, one in it, or one of a list, function, sum, recursive
   or polymorphic type */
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
   what a lone value is lifted into. A recursive type is what it unrolls to. None
   for any other type, and for one that is nothing but labels, as
   `type R = (x=R)`. */
let sole_labeled_field:
  (Ctx.t, Typ.t) => option((TupleEntry.t(Typ.t), LabeledTuple.label, Typ.t));
/* Whether a tuple whose only entry is of type `entry` has the wrong label for
   a tuple type whose only field is of type `field`, rather than being that
   field's value with its label left out */
let mislabels_sole_field: (Ctx.t, ~field: Typ.t, TupleEntry.t(Typ.t)) => bool;
/* The entries of a tuple literal; None for any other expression, also for one in
   parentheses */
let literal_entries: Exp.t => option(list(TupleEntry.t(Exp.t)));
/* The literal eligible for a singleton wrapper, or an already typed term. */
let label_source: (Ctx.t, Exp.t) => TupleEntry.source(Exp.t);
/* A tuple pattern with names, setting aside repeated ones. */
let labeled_pattern: Pat.t => option(list(TupleEntry.t(Pat.t)));
/* The labels that are missing around such a literal for it to be of a type,
   outermost first, and the type expected within them. None if its own labels are
   wrong instead. */
let labels_missing_around:
  (Ctx.t, Typ.t, list(TupleEntry.t('e))) =>
  option((list(LabeledTuple.label), Typ.t));
let shape_mismatch_message:
  (~written_size: int=?, Ctx.t, ~ana: Typ.t, ~syn: Typ.t) =>
  option(list(Message.part));
/* What to add to a message showing these types, `ana` the expected one if
   any, when they do not fit only because of entries that take no label. Shown
   (Typ.as_shown), such an entry reads as one that could take it. */
let hidden_label_message:
  (Ctx.t, ~ana: Typ.t=?, list(Typ.t)) => option(list(Message.part));
/* Whether the labels a tuple repeats, marked themselves, already say why it
   does not fit `ana`, given how many entries are `written` and how many are
   `distinct` (count_distinct) */
let repeats_explain_misfit:
  (Ctx.t, ~ana: Typ.t, ~written: int, ~distinct: int) => bool;
/* A constructor pattern or its application. */
let is_constructed_pat: Pat.t => bool;
/* The type of a tuple's entry that is written without a label, given its value
   and that value's type. It has none when the program runs either, so none may
   be expected of it, unless it is a hole before elaboration. */
let type_of_unlabeled: (Ctx.t, Exp.t, Typ.t) => TupleEntry.t(Typ.t);

type partial_application = {
  /* The function's fields, each with the argument or deferral that goes there,
     labeled as it is inferred to be. A deferral has the number of the argument it
     takes. */
  placed: list((TupleEntry.t(Typ.t), TupleEntry.t(Exp.t))),
  /* The type of the rest: the deferrals in the order written, each with its
     parameter's name. f(c=_, 2, _) of (a=Int, b=Int, c=Int) takes
     (c=Int, b=Int). A label that is still a hole, of an argument, of a deferral
     or of the parameter a deferral is for, says nothing yet: the type is
     unknown then. */
  left: Typ.t,
};
/* The partial application of a function with these fields, where `ana` is
   expected. The rest has no labels where a function of arguments without labels
   is expected. An argument given has its place, whatever labels the rest has:
   in f(_, 2, _)(c=1, 3), 2 is b, c is 1 and a is 3. */
let partial_application:
  (
    Ctx.t,
    ~ana: Typ.t,
    list(TupleEntry.t(Typ.t)),
    list(TupleEntry.t(Exp.t))
  ) =>
  partial_application;
/* Cast the remaining arguments to their type if it checks labels. */
let ascribe_partial_application:
  (Ctx.t, ~ty_out: Typ.t, partial_application, Exp.t) => list(Exp.t);
/* Match a tuple's entries with the tuple type it is expected to be: the
   entries as matched, with the labels they are inferred to have; their
   expected types; and whether the labels check_label marks are all that is
   wrong with the tuple */
let match_entries:
  (
    Ctx.t,
    ~pattern: bool=?,
    ~expected_labels: option(expected_labels),
    Typ.t,
    list(TupleEntry.t('e))
  ) =>
  (
    list((option(Label.t), TupleEntry.t('e))),
    list(TupleEntry.t(Typ.t)),
    bool,
  );
let apply_inferred_label_exp:
  (~inferred_label: option(string), Info.exp, Map.t) => (Info.exp, Map.t);
let apply_inferred_label_pat:
  (~inferred_label: option(string), Info.pat, Map.t) => (Info.pat, Map.t);
