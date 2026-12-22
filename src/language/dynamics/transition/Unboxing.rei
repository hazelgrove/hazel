type unboxed_tfun =
  | TypFun(TPat.t, Exp.t, option(string));
[@deriving show({ with_path: false })]
type unboxed_fun =
  | Constructor(string)
  | FunEnv(Pat.t, Exp.t, Environment.t(Exp.t))
  | FunNoEnv(Pat.t, Exp.t)
  | BuiltinFun(string)
  | DeferredAp(DHExp.t, list(DHExp.t));
type unbox_request('a) =
  | Atom(Atom.kind('a)): unbox_request('a)
  | Label: unbox_request(string)
  | Tuple(int): unbox_request(list(DHExp.t))
  | TupLabel(DHPat.t): unbox_request(DHExp.t)
  | ListLit: unbox_request((list(DHExp.t), option(Typ.t)))
  | ListLitn(int): unbox_request(list(DHExp.t))
  | Cons: unbox_request((DHExp.t, DHExp.t))
  | SumNoArg(string): unbox_request(unit)
  | SumWithArg(string): unbox_request(DHExp.t)
  | TypFun: unbox_request(unboxed_tfun)
  | Fun: unbox_request(unboxed_fun)
  | TupleElementPivot(LabeledTuple.label)
    : unbox_request((LabeledTuple.label, list(DHExp.t)))
  | LabeledTupleProjection(LabeledTuple.label): unbox_request(DHExp.t)
  | LabeledTupleEntries
      : unbox_request(list((option(LabeledTuple.label), DHExp.t)));
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type unboxed('a) =
  | DoesNotMatch
  | IndetMatch
  | Matches('a);
let ( let* ): (unboxed('a), 'a => unboxed('b)) => unboxed('b);
let unbox: (unbox_request('a), DHExp.t) => unboxed('a);
