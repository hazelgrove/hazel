/* What was inferred at this place, in slot order. The map owns these
   answers, so a caller observes exactly the check that made the marks. */
let answers: (StaticsBase.Map.t, Id.t) => list(Solver.answer);

type t;
let detached: unit => t;
let replaying: t => bool;
let checkpoint: (t, unit) => unit;
let active: t => bool;
let definition: (t, ~named: bool, Pat.t, Exp.t) => t;
let body: t => t;
let root: (t, Ctx.t, Id.t, Solver.place) => Typ.t;
let introduce: (t, Ctx.t, Typ.t, Exp.t, Exp.t) => bool;
let selects: (t, Id.t, list(Grammar.type_part)) => unit;
let parameter: (t, Ctx.t, Id.t, Typ.t) => Typ.t;
let declaration: (t, Ctx.t, Typ.t) => Typ.t;
let has_written_hole: Typ.t => bool;
let annotation:
  (~waiting: bool=?, ~map: StaticsBase.Map.t=?, t, Ctx.t, Typ.t) => Typ.t;
let fits:
  (~for_call: bool=?, ~met: option(Typ.t)=?, t, Ctx.t, Id.t, Typ.t, Typ.t) =>
  unit;
let join: (t, Ctx.t, list(Id.t), list(Typ.t)) => unit;
/* Already matched fields, even if another label is missing. */
let remember_entries:
  (t, Ctx.t, list(TupleEntry.t(Typ.t)), list(TupleEntry.t(Typ.t))) => unit;
let at_tuple: (t, Ctx.t, Exp.t, Typ.t) => Typ.t;
let meet:
  (
    ~joining: Typ.joining=?,
    ~empty: Typ.t,
    t,
    Ctx.t,
    list(Info.exp),
    list(Id.t),
    list(Typ.t)
  ) =>
  option(Typ.t);
let at_join: (t, Id.t, Typ.t, Known.t) => Known.t;
let branches:
  (
    ~joining: Typ.joining,
    t,
    Ctx.t,
    list(Info.exp),
    list(Id.t),
    list(Typ.t)
  ) =>
  (Typ.t, list(Mark.t));
let under: (t, list(TPat.t), list(TPat.t)) => unit;
let close: (t, t) => unit;
let export_type: (t, t, Ctx.t, Typ.t) => Typ.t;
/* Reading a missing definition is independent of inserting arguments. */
let instance: (t, Ctx.t, Exp.t, Typ.t) => option(Typ.t);
let result_head: (t, Ctx.t, Exp.t, Typ.t, Info.exp, Typ.t) => unit;
let callable: (t, Ctx.t, Typ.t) => Typ.t;
let instantiate:
  (
    t,
    Ctx.t,
    Exp.t,
    ~applied: bool,
    ~constructor: bool,
    ~ana: Typ.t,
    ~syn: Typ.t,
    ~mismatch: bool
  ) =>
  option((list(list(Typ.t)), Typ.t));
let apply:
  (
    ~user_term: Exp.t,
    ~casts: Exp.t => list(Exp.t),
    Exp.t,
    list(list(Typ.t))
  ) =>
  Exp.t;
let run:
  (option(t), t => (Info.exp, Exp.t, StaticsBase.Map.t)) =>
  (Info.exp, Exp.t, StaticsBase.Map.t);
