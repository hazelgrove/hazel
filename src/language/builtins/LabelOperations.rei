/* What the builtins on a tuple's labels return: project_labels, select_labels,
   omit_labels, omit_all_labels and, for each row, group_by_label. It is said
   once, for entries of any kind. The builtins (BuiltinsTupleOperations) make a
   value of it, and their statics (CustomStatics) a type, so that the type says
   of each entry's label what the value has. */

/* An entry of the result */
type part('e) =
  /* one that has no label, whatever it had in the argument */
  | NoLabel('e)
  /* one that has the label it was asked for by */
  | Named(LabeledTuple.label, 'e)
  /* one of the argument's, with the label it has there, if any */
  | AsItWas(TupleEntry.t('e));

/* The fields of the labels asked for; a label is None if it is not known.
   project leaves the labels out, and select keeps them. */
let project:
  (
    ~field: option(LabeledTuple.label) => 'e,
    list(option(LabeledTuple.label))
  ) =>
  list(part('e));
let select:
  (
    ~field: option(LabeledTuple.label) => 'e,
    list(option(LabeledTuple.label))
  ) =>
  list(part('e));

/* The entries without those of the names */
let omit:
  (list(LabeledTuple.label), list(TupleEntry.t('e))) => list(part('e));
/* The entries without their labels */
let omit_all: list(TupleEntry.t('e)) => list(part('e));
/* The entries left once one was taken out */
let rest: list(TupleEntry.t('e)) => list(part('e));

/* The tuple. An entry alone and without a label is written with `_`, as there
   is no tuple of one plain entry. */
let value: list(part(Exp.t)) => Exp.t;

/* Its type. An entry without a label takes none either: `?` is `(?)` there.
   Where a single entry is left whose label is open, nothing is known of the
   tuple: it has the label the value had, or a `_`. A label asked for twice is
   an error, and no entry has it, in the value as in the type, where `?` is
   `(?)` for it too. */
let type_: list(part(Typ.t)) => Typ.t;
