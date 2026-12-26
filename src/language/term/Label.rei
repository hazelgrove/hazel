/* A tuple entry's label, or the field named on the right of a dot:
   the term of the Label sort. */

[@deriving (show({ with_path: false }), sexp, yojson, enumerate, eq)]
type cls =
  | Invalid
  | EmptyHole
  | MultiHole
  | Label
  | ExplicitNonlabel;
include (module type of TermBase.Label);
let rep_id: t => Id.t;
let ids: t => list(Id.t);
let temp: term => t;
/* An implicit slot for any label in a type. */
let positional: unit => t;
let is_positional: t => bool;
/* The label's name, if it is a well-formed one */
let name: t => option(string);
/* What a label tells us when lining it up with another label: a written
   name, no label (an explicit `_`), or a label not known yet (a hole or a
   malformed label), which could still become any name */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type status =
  | Named(LabeledTuple.label)
  | NoLabel
  | UnknownLabel;
let status: t => status;
/* The label an entry labeled `l` has in its tuple's type, where a malformed
   one is a label hole */
let for_type: t => t;
/* Same kind of label with the same text; a malformed label's pieces are
   not compared */
let equal: (t, t) => bool;
let hole: list(TermBase.Any.t) => term;
let cls_of_term: Grammar.label_term('a) => cls;
let show_cls: cls => string;
