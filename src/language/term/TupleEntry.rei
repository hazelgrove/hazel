/* Tuple operations preserve written labels, including holes and malformed labels. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type t('e) = Grammar.tuple_entry(IdTagged.IdTag.t, 'e);

type label_status =
  Label.status = | Named(LabeledTuple.label) | NoLabel | UnknownLabel;
let label_status: t('e) => label_status;
/* Whether the entry's label is not known yet: a hole or a malformed label */
let label_unknown: t('e) => bool;
let is_explicit_nonlabel: t('e) => bool;
let drop_explicit_nonlabel:
  (~on_drop: 'e => 'e=?, list(t('e))) => list(t('e));

/* A written label with its `=`, as Labeled holds them; None if none is
   written */
type slot = option((IdTagged.IdTag.t, Label.t));

/* What an entry says about its label. Without a written one it is Open if
   it may yet have or take any label, or Closed if it has none. Which of the
   two depends on what the entry is:
   - a type's is Open if it is `?`, whose values may have a label, and
     otherwise Closed (Typ.label_claim);
   - one that is written out in an expression or a pattern is Open, as it
     takes the label of the place it goes to (term_claim);
   - a value's is Closed: while a program runs, no entry gets a label
     (value_claim). */
type claim =
  | Written(IdTagged.IdTag.t, Label.t)
  | Open
  | Closed;
let claim: (~unwritten: 'e => claim, t('e)) => claim;
let term_claim: t('e) => claim;
let value_claim: t('e) => claim;

/* The claim of a name that no label has: of an entry that is to take no
   other's place. Several of these are not a repeated name. */
let nowhere: claim;

/* A type entry's claim. Without a written label, it is Open if it is a bare
   `?`, also in a projector, and Closed otherwise: `(?)`, an alias of `?` and
   a type variable take no label. What every function on types keeps to:
   - rewriting an entry (map_type), filling in what is not known of it
     (Typ.match_synswitch) and the meet of two (Typ.meet) leave it Closed, or
     written with `_`, if it was, or for a meet if either was. `?` is then
     `(?)`, also in a normalized type: only a program writes a `_`, and
     nothing else is shown with one;
   - two types that count as equal (Equality.semantic,
     Typ.equal_up_to_aliases) have the same entries Open. So a value of the one
     is one of the other, and needs no cast (StaticsBase.cast_unless_equal):
     the cast from (?, Int) to (_=?, Int) stops a value (a=1, 2). */
let type_claim: t(TermBase.Typ.t) => claim;
let type_unknown: TermBase.Typ.t => option(TermBase.type_provenance);
let both_or_neither_open: (t(TermBase.Typ.t), t(TermBase.Typ.t)) => bool;
/* Whether the entry's claim is Closed */
let type_is_closed: t(TermBase.Typ.t) => bool;
/* The entry, taking no label if that is asked: a bare `?` becomes `(?)`. */
let close_type_if: (bool, t(TermBase.Typ.t)) => t(TermBase.Typ.t);
/* The entry with the function applied to its type. One that takes no label
   still takes none if that leaves `?`, as reducing does with (?), an alias of
   `?` and `Id(?)`, and as substituting `?` for a type variable does. Whatever
   makes one type of another goes through its entries with this. */
let map_type:
  (TermBase.Typ.t => TermBase.Typ.t, t(TermBase.Typ.t)) => t(TermBase.Typ.t);

/* Whether two entries fit each other as far as their labels go, and the
   label an entry that is both would have. Statics (Typ.meet), casts
   (Ascriptions), matching (PatternMatch) and proofs (ProofHacks) all ask
   this, so that they agree. The rules:
   - An Open entry agrees with every entry, and has the other's label.
   - A Closed entry and an explicit `_` both have no label: they agree with
     each other, and differ from a name.
   - Two names agree if they are the same, and differ otherwise.
   - A label hole (or a malformed label) could be filled to agree or to
     differ with whatever is not Open, so that is not known yet. What is
     known of the label if they do agree comes with the answer.
   Filling a hole never changes an answer other than "not known yet". */
type lined_up =
  | Agree(slot)
  | Differ
  | NotKnownYet(slot);
let line_up: (claim, claim) => lined_up;

/* Whether two entries fit each other or may yet, by line_up */
let may_line_up: (claim, claim) => bool;

/* Whether two tuples fit each other in place, as far as their labels go, and
   the labels a tuple that is both would have. Besides line_up of each pair
   of entries, no tuple has a label twice: (?, a=Int) and (a=Int, ?) do not
   fit, as both entries would be labeled a, nor can a label hole be a name
   that its own tuple has already. (a=Int, ?) and (1, ?=2) may not fit: the
   hole could be filled with a. A label one tuple repeats by itself is an
   error of its own, and is not counted.

   With `shared_holes` (default false), a label hole that is written the same
   at one place of both tuples is one hole, as in a type that is used twice.
   It is the same label however it is filled, and the other entries are judged
   as they are beside a known label: (?=Int, ?) and (?=Int, Int) fit. */
type all_lined_up =
  | Fit(list(slot))
  | MayFit(list(slot)) /* once the label holes are filled */
  | Misfit;
let line_up_all:
  (~shared_holes: bool=?, list(claim), list(claim)) => all_lined_up;

/* The entries in the order of the places they go to, given what each says
   about its label. They stay as they are if they fit or may fit in place
   (line_up_all). Otherwise each goes to the place of its name, if there is
   one, and the others keep their order as far as line_up lets them. Where no
   label is repeated, this is an order that may fit whenever some order may,
   and otherwise one in which as many entries as can have a place that fits.
   Entries once arranged stay as they are when they are arranged again, also
   where nothing fits: a repeated label's place goes to the entry that is at
   it, if one is, and else to the first. Of the entries, or places, with a
   repeated label, those that no such place, or entry, is left for are taken as
   unlabeled, and so keep the written order: the error is theirs, and a type
   need not have their label (StaticsBase.refined_by_binder leaves it out). */
let arrange:
  (~place: 'p => claim, ~entry: 'e => claim, list('p), list('e)) => list('e);

/* The entries in the order of the places' names, where the names alone decide
   it: every place and every entry has a known one, no name is there twice,
   and both have the same. None otherwise. What arrange does beyond this is
   for a tuple that is written out: with a hole or an entry without a label, a
   more precise type may put a value's entries in another order. */
let in_order_of_names:
  (~place: 'p => claim, ~entry: 'e => claim, list('p), list('e)) =>
  option(list('e));

/* Whether two finished values' labels agree, by line_up; None if it is not
   known yet */
let labels_agree: (t('e1), t('e2)) => option(bool);

/* An entry with the label line_up gives */
let with_slot: (slot, 'e) => t('e);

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
let value_at_eq: (Id.t, list(t('e))) => option('e);
let value_at_label: (Id.t, list(t('e))) => option('e);
let with_values: (list(t('e1)), list('e2)) => list(t('e2));
let extension: (list(t('e)), list(t('e))) => list(t('e));

/* Whether some valid fill of an unknown label (one that duplicates no label
   on its own side) makes extending the first entries with the second join
   two entries under one label. Which labels are unknown is asked of
   label_unknown: a value's by TupleEntry's own, a type's by
   Typ.is_open_entry, as an entry of type `?` may have a labeled value. */
let extension_may_collide:
  (~label_unknown: t('e) => bool, list(t('e)), list(t('e))) => bool;
