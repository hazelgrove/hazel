/* In a tuple let, functions see themselves and each other. Plain entries
   see the surrounding scope, and their names are outside the recursion. */
let definition_head:
  (~read: TermBase.Typ.t => (Ctx.t, TermBase.Typ.t)=?, TermBase.Exp.t) =>
  TermBase.Exp.t;
let is_fun:
  (~read: TermBase.Typ.t => (Ctx.t, TermBase.Typ.t)=?, TermBase.Exp.t) => bool;
let has_function:
  (~read: TermBase.Typ.t => (Ctx.t, TermBase.Typ.t)=?, TermBase.Exp.t) => bool;
let possible:
  (
    ~read: TermBase.Typ.t => (Ctx.t, TermBase.Typ.t)=?,
    option(int),
    TermBase.Exp.t
  ) =>
  bool;

type group = {
  functions: list((string, TermBase.Exp.t)),
  plain: list(TermBase.Exp.t),
  delayed: list(TermBase.Exp.t),
};

/* Source walks have the written aliases of their local declarations. */
let source:
  (TyVar.t => option(TermBase.Typ.t), TermBase.Typ.t) =>
  (Ctx.t, TermBase.Typ.t);
let group:
  (
    ~read: TermBase.Typ.t => (Ctx.t, TermBase.Typ.t)=?,
    Pat.t,
    TermBase.Exp.t
  ) =>
  group;
let outside: (group, TermBase.Exp.t) => bool;
let binds: (~except: TermBase.Exp.t=?, group, string) => bool;
let pattern: (group, Pat.t) => Pat.t;
let map_eager:
  (
    ~delayed: TermBase.Exp.t => unit=?,
    ~leaf: TermBase.Exp.t => TermBase.Exp.t,
    ~changed: TermBase.Exp.t => TermBase.Exp.t,
    TermBase.Exp.t
  ) =>
  TermBase.Exp.t;
