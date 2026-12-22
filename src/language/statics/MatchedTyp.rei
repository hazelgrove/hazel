let head: (Ctx.t, Typ.t) => Typ.t;
let arrow:
  (Ctx.t, Typ.t) =>
  option(
    (Grammar.typ_t(IdTagged.IdTag.t), Grammar.typ_t(IdTagged.IdTag.t)),
  );
let arrow_tolerant: (Ctx.t, Typ.t) => (Typ.t, Typ.t);
/* The binder pattern and body of a `poly`; None of a type that is not one.
   For the synthetic expected type, `poly ? -> ?` with no binder pattern. */
let poly_pair:
  (Ctx.t, Typ.t) =>
  option((option(Grammar.tpat_t(IdTagged.IdTag.t)), Typ.t));
let poly_pair_tolerant:
  (Ctx.t, Typ.t) => (option(Grammar.tpat_t(IdTagged.IdTag.t)), Typ.t);
let prod_strict:
  (
    Ctx.t,
    list('a),
    'a => option((LabeledTuple.label, 'a)),
    Typ.t,
    (LabeledTuple.label, 'a) => 'a
  ) =>
  (list('a), option(list(Typ.t)));
let prod:
  (
    Ctx.t,
    list('a),
    'a => option((LabeledTuple.label, 'a)),
    Typ.t,
    (LabeledTuple.label, 'a) => 'a
  ) =>
  (list('a), list(Typ.t));
let list_strict: (Ctx.t, Typ.t) => option(Grammar.typ_t(IdTagged.IdTag.t));
let list_tolerant: (Ctx.t, Typ.t) => Typ.t;
let args: (Ctx.t, Typ.t, int) => Core.result(list(Typ.t), int);
let label: (Ctx.t, Typ.t) => option((Typ.t, Typ.t));

/* Unroll a type already in weak head normal form. A self-loop has no
   unrolling and stays a Rec, which has no shape. */
let head_of_whnf: (Ctx.t, Typ.t) => Typ.t;

/* Whether the sum an expected type denotes declares a constructor: not at
   all, or as the variant with this declaration id (None if invalid). */
type ana_ctr_decl =
  | NotInAna
  | DeclaredInAna(option(Id.t));

/* Whether the sum that the expected type [ana] (or its result, for
   `C(arg)`) denotes declares the constructor [name]. */
let ana_ctr_decl: (Ctx.t, Constructor.t, Typ.t) => ana_ctr_decl;
