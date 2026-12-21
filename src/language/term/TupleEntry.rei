/* Tuple operations preserve written labels, including holes and malformed labels. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type t('e) = Grammar.tuple_entry(IdTagged.IdTag.t, 'e);

type label_status =
  Label.status = | Named(LabeledTuple.label) | NoLabel | UnknownLabel;
let label_status: t('e) => label_status;
/* Whether the entry's label is not known yet: a hole or a malformed label */
let label_unknown: t('e) => bool;
let labels_agree: (t('e1), t('e2)) => option(bool);
/* For name lookup only: None does not imply that the entry is unlabeled. */
let known_label_name: t('e) => option(LabeledTuple.label);
let get_label: t('e) => option((LabeledTuple.label, t('e)));
/* The label an entry placed at a field named `name` is inferred to have:
   only an unlabeled entry takes it. One whose label slot was written,
   even as _ or ?, keeps what it wrote. */
let inferred_label:
  (LabeledTuple.label, t('e)) => option(LabeledTuple.label);
let value: t('e) => 'e;
let unlabeled_value: t('e) => option('e);
let map: ('e1 => 'e2, t('e1)) => t('e2);
let labeled: (LabeledTuple.label, 'e) => t('e);
let with_inferred_label: (LabeledTuple.label, t('e)) => t('e);
let find: (LabeledTuple.label, list(t('e))) => option('e);
let eq_ids: list(t('e)) => list(Id.t);
let with_values: (list(t('e1)), list('e2)) => list(t('e2));
let with_elaborated_value: (t('e1), 'e2) => t('e2);
let with_elaborated_values: (list(t('e1)), list('e2)) => list(t('e2));
let extension: (list(t('e)), list(t('e))) => list(t('e));

/* Whether some valid fill of an unknown label (one that duplicates no label
   on its own side) makes extending the first entries with the second join
   two entries under one label */
let extension_may_collide: (list(t('e)), list(t('e))) => bool;
