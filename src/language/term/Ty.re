/* A computed type: what statics and the evaluator work with, as opposed to
   a type as written (Grammar's typ_t). Computing a type resolves what only
   written types have, namely parentheses, projectors, signatures, product
   projections and extensions, and the syntax of a hole. It is defined
   outside Grammar so that every stage's terms can share it.

   'ann is the annotation, which holds the ids errors are reported at;
   'exp is the expression a proof type is about. */

open Util;

[@deriving (show({with_path: false}), sexp, yojson, eq)]
type hole =
  | EmptyHole
  | Invalid(string)
  | MultiHole;

[@deriving (show({with_path: false}), sexp, yojson, eq)]
type provenance =
  | SynSwitch
  | Hole(hole)
  | Internal;

[@deriving (show({with_path: false}), sexp, yojson, eq)]
type t('ann, 'exp) = Annotated.t(term('ann, 'exp), 'ann)
and term('ann, 'exp) =
  | Unknown(provenance)
  | Atom(Atom.cls)
  | DrvQuoteTy(DrvSort.t)
  | Var(TypVar.t)
  | List(t('ann, 'exp))
  | Arrow(t('ann, 'exp), t('ann, 'exp))
  | Sum(ConstructorMap.t(t('ann, 'exp)))
  | Prod(list(entry('ann, 'exp)))
  /* the type of a backtick label value */
  | Label(LabelName.t)
  | Rec(binder('ann), t('ann, 'exp))
  | Poly(binder('ann), t('ann, 'exp))
  | ProofOf('exp)
/* A labeled entry's first annotation is its `=` tile's */
and entry('ann, 'exp) =
  | Labeled('ann, label('ann), t('ann, 'exp))
  | Unlabeled(t('ann, 'exp))
/* None: the label is a hole or did not parse */
and label('ann) = Annotated.t(option(LabelName.t), 'ann)
/* None: the bound variable is a hole or did not parse */
and binder('ann) = Annotated.t(option(TypVar.t), 'ann);
