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
/* The labels a tuple with these entries, analyzed against [ana], may have, if
   they are known; None when an open entry of [ana] may take them, or [ana] is
   not a product. A single entry may have none where no tuple is expected. */
let expected_labels_of_ana:
  (Ctx.t, Typ.t, list(TupleEntry.t('e))) => option(expected_labels);
/* Whether no tuple is of the type. A type not known yet may still turn out to
   be a tuple type. */
let is_no_tuple: (Ctx.t, Typ.t) => bool;

/* The field of a tuple type with one labeled field, and its label and type;
   None for any other type */
let sole_labeled_field:
  (Ctx.t, Typ.t) => option((TupleEntry.t(Typ.t), LabeledTuple.label, Typ.t));
/* Whether a tuple whose only entry is of type `entry` has the wrong label for
   a tuple type whose only field is of type `field`, rather than being that
   field's value with its label left out */
let mislabels_sole_field: (Ctx.t, ~field: Typ.t, TupleEntry.t(Typ.t)) => bool;
let shape_mismatch_message:
  (~written_size: int=?, Ctx.t, ~ana: Typ.t, ~syn: Typ.t) => option(string);
/* Whether the labels a tuple repeats, marked themselves, already say why it
   does not fit `ana`, given how many entries are `written` and how many of
   them are `distinct`, those its type has */
let repeats_explain_misfit:
  (Ctx.t, ~ana: Typ.t, ~written: int, ~distinct: int) => bool;
/* A partial application's arguments and deferrals, each with the field of its
   function that it goes to. Applied to the rest, it is to be what the function
   is, applied to all of them at once. */
type partial_application = {
  fields: list(TupleEntry.t(Typ.t)),
  /* with the labels they are inferred to have */
  args: list(TupleEntry.t(Exp.t)),
  /* The type of the rest, in the order the deferrals are written in. It has the
     names of the function's parameters, unless a label in the rest could still
     move an argument to another one: then it takes none. */
  left: Typ.t,
  /* Whether the function is to cast them: to its own order, if the names, all
     known, have them in another, or because a label is not its parameter's */
  to_cast: bool,
};
let partial_application:
  (list(TupleEntry.t(Typ.t)), list(TupleEntry.t(Exp.t))) =>
  partial_application;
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
