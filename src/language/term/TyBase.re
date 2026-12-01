/* A computed type: what statics and the evaluator work with, as opposed to
   a type as written (Grammar's typ_t). Computing a type resolves what only
   written types have, namely parentheses, projectors, signatures, product
   projections and extensions, and the syntax of a hole. It is defined
   outside Grammar so that every stage's terms can share it; Ty is its
   instance at IdTag annotations, with the algorithms over it.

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

let entry_value: entry('ann, 'exp) => t('ann, 'exp) =
  fun
  | Labeled(_, _, t)
  | Unlabeled(t) => t;

/* The entry's label, if it has a well-formed one */
let entry_label: entry('ann, 'exp) => option(LabelName.t) =
  fun
  | Labeled(_, l, _) => l.term
  | Unlabeled(_) => None;

let map_entry =
    (f: t('ann, 'exp) => t('ann, 'exp), entry: entry('ann, 'exp))
    : entry('ann, 'exp) =>
  switch (entry) {
  | Labeled(eq, l, t) => Labeled(eq, l, f(t))
  | Unlabeled(t) => Unlabeled(f(t))
  };

/* [ty] with every annotation, its labels' and binders' too, mapped by [f] */
let rec map_ann = (f: 'a => 'b, ty: t('a, 'exp)): t('b, 'exp) => {
  term:
    switch (ty.term) {
    | Unknown(p) => Unknown(p)
    | Atom(cls) => Atom(cls)
    | DrvQuoteTy(sort) => DrvQuoteTy(sort)
    | Var(x) => Var(x)
    | Label(name) => Label(name)
    | ProofOf(e) => ProofOf(e)
    | List(t) => List(map_ann(f, t))
    | Arrow(t1, t2) => Arrow(map_ann(f, t1), map_ann(f, t2))
    | Sum(m) => Sum(ConstructorMap.map(map_ann(f), m))
    | Prod(entries) =>
      Prod(
        List.map(
          ~f=
            fun
            | Labeled(eq, l, t) =>
              Labeled(f(eq), Annotated.map(Fn.id, f, l), map_ann(f, t))
            | Unlabeled(t) => Unlabeled(map_ann(f, t)),
          entries,
        ),
      )
    | Rec(b, t) => Rec(Annotated.map(Fn.id, f, b), map_ann(f, t))
    | Poly(b, t) => Poly(Annotated.map(Fn.id, f, b), map_ann(f, t))
    },
  annotation: f(ty.annotation),
};

/* [ty] with [f] applied to each of its immediate component types */
let map_children =
    (f: t('a, 'exp) => t('a, 'exp), ty: t('a, 'exp)): t('a, 'exp) => {
  ...ty,
  term:
    switch (ty.term) {
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Var(_)
    | Label(_)
    | ProofOf(_) => ty.term
    | List(t) => List(f(t))
    | Arrow(t1, t2) => Arrow(f(t1), f(t2))
    | Sum(m) => Sum(ConstructorMap.map(f, m))
    | Prod(entries) => Prod(List.map(~f=map_entry(f), entries))
    | Rec(b, t) => Rec(b, f(t))
    | Poly(b, t) => Poly(b, f(t))
    },
};
