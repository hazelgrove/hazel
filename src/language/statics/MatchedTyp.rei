/* Project from a matched unknown while keeping its origin and path. */
let part_of_unknown: (Ctx.t, Grammar.type_part, Typ.t) => Typ.t;

let head: (Ctx.t, Typ.t) => Typ.t;
/* The class of the atomic type that a type is, whether written as itself, by
   an alias, or unfolded from a recursive type. */
let atom: (Ctx.t, Typ.t) => option(Atom.cls);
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
let instantiate_polys:
  (
    Ctx.t,
    Typ.t,
    ~stop: (int, Typ.t) => bool,
    ~args_of: (int, list(TPat.t)) => list(Typ.t)
  ) =>
  (list(list(Typ.t)), Typ.t);
let prod_strict:
  (Ctx.t, list('a), 'a => TupleEntry.claim, Typ.t) =>
  (list('a), option(list(TupleEntry.t(Typ.t))));
let prod:
  (Ctx.t, list('a), 'a => TupleEntry.claim, Typ.t) =>
  (list('a), list(TupleEntry.t(Typ.t)));
let list_strict: (Ctx.t, Typ.t) => option(Grammar.typ_t(IdTagged.IdTag.t));
let list_tolerant: (Ctx.t, Typ.t) => Typ.t;
let args:
  (Ctx.t, Typ.t, int) => Core.result(list(TupleEntry.t(Typ.t)), int);

/* Whether the sum an expected type denotes declares a constructor: not at
   all, or as the variant with this declaration id (None if invalid). */
type ana_ctr_decl =
  | NotInAna
  | DeclaredInAna(option(Id.t));

/* The declaration and type of the constructor expected here. */
let constructor:
  (Ctx.t, Constructor.t, Typ.t) => (ana_ctr_decl, option(Typ.t));

/* Whether the sum that the expected type [ana] (or its result, for
   `C(arg)`) denotes declares the constructor [name]. */
let ana_ctr_decl: (Ctx.t, Constructor.t, Typ.t) => ana_ctr_decl;
