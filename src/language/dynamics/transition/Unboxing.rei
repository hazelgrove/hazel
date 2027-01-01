type unboxed_tfun =
  | TypFun(TPat.t, Exp.t, option(string), option(Environment.t(Exp.t)));
[@deriving show({ with_path: false })]
type unboxed_fun =
  | Constructor(string)
  | Fun(Pat.t, Exp.t, option(Environment.t(Exp.t)))
  | BuiltinFun(string)
  | DeferredAp(DHExp.t, list(TupleEntry.t(DHExp.t)));
/* What a labeled projection reaches into: a tuple's entries, or the
   elements of a list, each projected in turn, with their type */
type projection_target =
  | Entries(list(TupleEntry.t(DHExp.t)))
  | Elements(list(DHExp.t), Typ.t);
type unbox_request('a) =
  | Atom(Atom.kind('a)): unbox_request('a)
  | Label: unbox_request(string)
  /* Positional: indet if any entry may carry a label */
  | Tuple(int): unbox_request(list(DHExp.t))
  | TupleEntriesN(int): unbox_request(list(TupleEntry.t(DHExp.t)))
  | ListLit: unbox_request((list(DHExp.t), Typ.t))
  | ListLitn(int): unbox_request(list(DHExp.t))
  | Cons: unbox_request((DHExp.t, DHExp.t))
  | SumNoArg(string): unbox_request(unit)
  | SumWithArg(string): unbox_request(DHExp.t)
  | Variant: unbox_request((string, option(DHExp.t)))
  | TypFun: unbox_request(unboxed_tfun)
  | Fun: unbox_request(unboxed_fun)
  | TupleElementPivot(LabeledTuple.label)
    : unbox_request((LabeledTuple.label, list(TupleEntry.t(DHExp.t))))
  | LabeledTupleProjection(LabeledTuple.label)
    : unbox_request(projection_target)
  | TupleEntries: unbox_request(list(TupleEntry.t(DHExp.t)));
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type unboxed('a) =
  | DoesNotMatch
  | IndetMatch
  | Matches('a);
let ( let* ): (unboxed('a), 'a => unboxed('b)) => unboxed('b);
let unbox: (unbox_request('a), DHExp.t) => unboxed('a);

/* A dot either returns one value directly, maps over rows, or is stuck. */
type selection =
  | Selected(DHExp.t)
  | Rows(string, list(DHExp.t), Typ.t)
  | Unresolved;
let select: (DHExp.t, Label.t) => selection;

/* Look through value wrappers on data, rejecting a failed cast.
   For a function, use unbox to keep its closure. */
let read_data: (unbox_request('a), DHExp.t) => option('a);
let read_pair: DHExp.t => option((DHExp.t, DHExp.t));
let read_triple: DHExp.t => option((DHExp.t, DHExp.t, DHExp.t));
/* Known items and the unreadable tail, if any. */
let list_prefix: DHExp.t => (list(DHExp.t), option(DHExp.t));
