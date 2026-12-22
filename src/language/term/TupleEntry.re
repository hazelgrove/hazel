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

/* A written label with its `=`, as Labeled holds them; None if the entry has
   none */
type slot = option((IdTagged.IdTag.t, Label.t));

/* What an entry says about its label */
type claim =
  | Written(IdTagged.IdTag.t, Label.t)
  | Open
  | Closed;

let claim = (~unwritten: 'e => claim, entry: t('e)): claim =>
  switch (entry) {
  | Labeled(eq, l, _) => Written(eq, l)
  | Unlabeled(v) => unwritten(v)
  };

let term_claim = (entry: t('e)): claim =>
  claim(~unwritten=_ => Open, entry);

type lined_up =
  | Agree(slot)
  | Differ
  | NotKnownYet(slot);

let line_up = (c1: claim, c2: claim): lined_up =>
  switch (c1, c2) {
  | (Open, Written(eq, l))
  | (Written(eq, l), Open) => Agree(Some((eq, l)))
  | (Open, Open | Closed)
  | (Closed, Open | Closed) => Agree(None)
  | (Written(eq, l), Closed)
  | (Closed, Written(eq, l)) =>
    switch (Label.status(l)) {
    | NoLabel => Agree(Some((eq, l)))
    | Named(_) => Differ
    | UnknownLabel => NotKnownYet(None)
    }
  | (Written(eq1, l1), Written(eq2, l2)) =>
    switch (Label.status(l1), Label.status(l2)) {
    | (Named(n1), Named(n2)) =>
      LabeledTuple.equal_label(n1, n2) ? Agree(Some((eq1, l1))) : Differ
    | (NoLabel, NoLabel) => Agree(Some((eq1, l1)))
    | (Named(_), NoLabel)
    | (NoLabel, Named(_)) => Differ
    | (UnknownLabel, Named(_) | NoLabel | UnknownLabel) =>
      NotKnownYet(Some((eq2, l2)))
    | (Named(_) | NoLabel, UnknownLabel) => NotKnownYet(Some((eq1, l1)))
    }
  };

/* Two finished values: an entry without a written label has none */
let labels_agree = (e1: t('e1), e2: t('e2)): option(bool) => {
  let closed = entry => claim(~unwritten=_ => Closed, entry);
  switch (line_up(closed(e1), closed(e2))) {
  | Agree(_) => Some(true)
  | Differ => Some(false)
  | NotKnownYet(_) => None
  };
};

let with_slot = (slot: slot, v: 'e): t('e) =>
  switch (slot) {
  | Some((eq, l)) => Labeled(eq, l, v)
  | None => Unlabeled(v)
  };

let take_label = (slot: slot, entry: t('e)): t('e) =>
  switch (entry, slot) {
  | (Unlabeled(v), Some((_, l))) =>
    let fresh: Label.t =
      switch (l.term) {
      | Label(_)
      | ExplicitNonlabel
      | EmptyHole
      | Invalid(_) => {
          term: l.term,
          annotation: {
            ...IdTagged.IdTag.fresh(),
            lexeme: l.annotation.lexeme,
          },
        }
      | MultiHole(_) => IdTagged.fresh(EmptyHole: TermBase.label_term)
      };
    Labeled(IdTagged.IdTag.fresh(), fresh, v);
  | (Unlabeled(_), None)
  | (Labeled(_), _) => entry
  };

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
let extension = (left: list(t('e)), right: list(t('e))): list(t('e)) => {
  let keyed = entry => (known_label_name(entry), entry);
  LabeledTuple.extension(
    List.map(left, ~f=keyed),
    List.map(right, ~f=keyed),
  )
  |> List.map(~f=snd);
};

/* Whether some valid fill of an unknown label makes extending left with
   right join two entries under one label. A fill may not duplicate a label
   on its own side, so an unknown label joins only an unknown label across,
   or a label named across that its own side does not name. */
let extension_may_collide = (left: list(t('e)), right: list(t('e))): bool => {
  let names = entries => List.filter_map(entries, ~f=known_label_name);
  let may_join = (side, across) =>
    List.exists(side, ~f=label_unknown)
    && (
      List.exists(across, ~f=label_unknown)
      || List.exists(names(across), ~f=name =>
           !List.mem(names(side), name, ~equal=String.equal)
         )
    );
  may_join(left, right) || may_join(right, left);
};
