/* An entry of a tuple: a value, labeled or not (Grammar.tuple_entry). */

[@deriving (show({ with_path: false }), sexp, yojson)]
type t('e) = Grammar.tuple_entry(IdTagged.IdTag.t, 'e);

let value: t('e) => 'e =
  fun
  | Labeled(_, _, v)
  | Unlabeled(v) => v;

/* The entry's label name, if it is labeled with a well-formed one */
let known_label_name: t('e) => option(LabeledTuple.label) =
  fun
  | Labeled(_, l, _) => Label.name(l)
  | Unlabeled(_) => None;

/* NoLabel covers both a plain entry and an explicit `_` */
type label_status =
  Label.status = | Named(LabeledTuple.label) | NoLabel | UnknownLabel;

let label_status: t('e) => label_status =
  fun
  | Unlabeled(_) => NoLabel
  | Labeled(_, l, _) => Label.status(l);

let label_unknown = (entry: t('e)): bool =>
  switch (label_status(entry)) {
  | UnknownLabel => true
  | Named(_)
  | NoLabel => false
  };

/* Whether two entries carry the same label; None while either label is
   unknown */
let labels_agree = (e1: t('e1), e2: t('e2)): option(bool) =>
  Label.statuses_agree(label_status(e1), label_status(e2));

let inferred_label = (name, entry: t('e)): option(LabeledTuple.label) =>
  switch (entry) {
  | Unlabeled(_) => Some(name)
  | Labeled(_) => None
  };

/* known_label_name in the shape LabeledTuple's helpers take */
let get_label = (entry: t('e)): option((LabeledTuple.label, t('e))) =>
  known_label_name(entry) |> Option.map(~f=name => (name, entry));

let map = (f: 'e1 => 'e2, entry: t('e1)): t('e2) =>
  switch (entry) {
  | Labeled(eq, l, v) => Labeled(eq, l, f(v))
  | Unlabeled(v) => Unlabeled(f(v))
  };

/* An entry labeled by statics or the evaluator rather than written by
   the user: its ids are fresh, so nothing in the syntax points at them. */
let labeled = (name: LabeledTuple.label, v: 'e): t('e) =>
  Labeled(
    IdTagged.IdTag.fresh(),
    IdTagged.fresh(Grammar.Label(name): TermBase.label_term),
    v,
  );

let find = (name: LabeledTuple.label, entries: list(t('e))): option('e) =>
  LabeledTuple.find_label(get_label, entries, name) |> Option.map(~f=value);

/* The ids of the entries' `=` tiles */
let eq_ids = (entries: list(t('e))): list(Id.t) =>
  List.concat_map(
    ~f=
      fun
      | Grammar.Labeled(eq: IdTagged.IdTag.t, _, _) => eq.ids
      | Unlabeled(_) => [],
    entries,
  );

/* The entries with their values replaced, in order */
let with_values = (entries: list(t('e1)), vs: list('e2)): list(t('e2)) =>
  List.map2_exn(entries, vs, ~f=(entry, v) => map(_ => v, entry));

/* An entry around its value's elaboration v. An explicit `_` only says
   the entry has no label, so its elaboration drops it. */
let with_elaborated_value = (entry: t('e1), v: 'e2): t('e2) =>
  switch (entry) {
  | Labeled(_, { term: ExplicitNonlabel, _ }, _)
  | Unlabeled(_) => Unlabeled(v)
  | Labeled(
      eq,
      { term: Label(_) | Invalid(_) | EmptyHole | MultiHole(_), _ } as l,
      _,
    ) =>
    Labeled(eq, l, v)
  };

/* with_elaborated_value over entries in order */
let with_elaborated_values =
    (entries: list(t('e1)), vs: list('e2)): list(t('e2)) =>
  List.map2_exn(entries, vs, ~f=with_elaborated_value);

/* Only entries known to have no label can be positional arguments. */
let unlabeled_value = (entry: t('e)): option('e) =>
  switch (label_status(entry)) {
  | NoLabel => Some(value(entry))
  | Named(_)
  | UnknownLabel => None
  };

/* Inference may label a plain entry, but never overwrites a written label,
   including a hole or an explicit non-label. */
let with_inferred_label = (name, entry: t('e)): t('e) =>
  switch (entry) {
  | Unlabeled(v) => labeled(name, v)
  | Labeled(_) => entry
  };

/* Keep whole entries: an unknown label is not an absent label. */
/* Whether filling an unknown label could make extending left with right
   join two entries under one label: an unknown label on one side, and a
   named or unknown label on the other. */
let extension_may_collide = (left: list(t('e)), right: list(t('e))): bool => {
  let labeled = entry =>
    switch (label_status(entry)) {
    | Named(_)
    | UnknownLabel => true
    | NoLabel => false
    };
  List.exists(left, ~f=label_unknown)
  && List.exists(right, ~f=labeled)
  || List.exists(right, ~f=label_unknown)
  && List.exists(left, ~f=labeled);
};

let extension = (left: list(t('e)), right: list(t('e))): list(t('e)) => {
  let keyed = entry => (known_label_name(entry), entry);
  LabeledTuple.extension(
    List.map(left, ~f=keyed),
    List.map(right, ~f=keyed),
  )
  |> List.map(~f=snd);
};
