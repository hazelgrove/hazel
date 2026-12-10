let head: (Ctx.t, Typ.t) => Typ.t;
let arrow:
  (Ctx.t, Typ.t) =>
  option(
    (Grammar.typ_t(IdTagged.IdTag.t), Grammar.typ_t(IdTagged.IdTag.t)),
  );
let arrow_tolerant: (Ctx.t, Typ.t) => (Typ.t, Typ.t);
let poly_pair:
  (Ctx.t, Typ.t) =>
  option(
    (
      option(Grammar.tpat_t(IdTagged.IdTag.t)),
      Grammar.typ_t(IdTagged.IdTag.t),
    ),
  );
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
