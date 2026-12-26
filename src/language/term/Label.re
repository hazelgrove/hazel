/* A tuple entry's label, or the field named on the right of a dot:
   the term of the Label sort. */

[@deriving (show({ with_path: false }), sexp, yojson, enumerate, eq)]
type cls =
  | Invalid
  | EmptyHole
  | MultiHole
  | Label
  | ExplicitNonlabel;

include TermBase.Label;

let rep_id: t => Id.t = IdTagged.rep_id;
let ids: t => list(Id.t) = IdTagged.ids;

let temp: term => t = term => {
  term,
  annotation: IdTagged.IdTag.temp(),
};

/* An implicit label slot in a type (fst, snd) makes no demand on
   the label of a value. A written hole may yet demand a particular
   label. As for implicit type applications, fresh copies stay implicit. */
let positional = (): t => {
  term: EmptyHole,
  annotation: IdTagged.IdTag.mk_internal([Id.mk_implicit()]),
};

let is_positional = (l: t) =>
  switch (l.term) {
  | EmptyHole => Id.is_implicit(rep_id(l))
  | _ => false
  };

/* The label's name, if it is a well-formed one */
let name = (l: t): option(string) =>
  switch (l.term) {
  | Label(name) => Some(name)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | ExplicitNonlabel => None
  };

/* What a label tells us when lining it up with another label: a written
   name, no label (an explicit `_`), or a label not known yet (a hole or a
   malformed label), which could still become any name */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type status =
  | Named(LabeledTuple.label)
  | NoLabel
  | UnknownLabel;

let status = (l: t): status =>
  switch (l.term) {
  | Label(name) => Named(name)
  | ExplicitNonlabel => NoLabel
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => UnknownLabel
  };

/* What a type built from an entry with label `l` says about it: a malformed
   label is one not known yet */
let for_type = (l: t): t =>
  switch (l.term) {
  | (Label(_) | ExplicitNonlabel) as term => temp(term)
  | EmptyHole
  | Invalid(_)
  | MultiHole(_) => temp(EmptyHole)
  };

/* Same kind of label with the same text; a malformed label's pieces are
   not compared */
let equal = (l1: t, l2: t): bool =>
  switch (l1.term, l2.term) {
  | (Label(s1), Label(s2))
  | (Invalid(s1), Invalid(s2)) => String.equal(s1, s2)
  | (EmptyHole, EmptyHole)
  | (MultiHole(_), MultiHole(_))
  | (ExplicitNonlabel, ExplicitNonlabel) => true
  | (Label(_) | Invalid(_) | EmptyHole | MultiHole(_) | ExplicitNonlabel, _) =>
    false
  };

let hole = (tms: list(TermBase.Any.t)): term =>
  switch (tms) {
  | [] => EmptyHole
  | [_, ..._] => MultiHole(tms)
  };

let cls_of_term: Grammar.label_term('a) => cls =
  fun
  | Invalid(_) => Invalid
  | EmptyHole => EmptyHole
  | MultiHole(_) => MultiHole
  | Label(_) => Label
  | ExplicitNonlabel => ExplicitNonlabel;

let show_cls: cls => string =
  fun
  | Invalid => "Invalid label"
  | EmptyHole => "Empty label hole"
  | MultiHole => "Broken label"
  | Label => "Label"
  | ExplicitNonlabel => "Explicitly unlabeled entry";
