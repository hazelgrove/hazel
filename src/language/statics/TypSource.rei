let parts: Typ.t => list(Typ.t);
let stamp_at: (Id.t, Typ.t) => Typ.t;
let stamp_both: (Id.t, Typ.t, Typ.t) => (Typ.t, Typ.t);
let unsourced: Typ.t => Typ.t;
type lookup = {
  nodes: list(Id.t) => list(Id.t),
  written: list(Id.t) => list(Id.t),
};
let sources: (StaticsBase.Map.t, list(Id.t)) => list(Id.t);
let nodes: (StaticsBase.Map.t, list(Id.t)) => list(Id.t);
let marks: list(Id.t) => Id.Set.t;
let is_source: (StaticsBase.Map.t, Id.t) => bool;
let binder_of: (StaticsBase.Map.t, Id.t) => option(Id.t);
let definition_of: (StaticsBase.Map.t, Id.t) => option(Id.t);
let binders: (StaticsBase.Map.t, Id.t) => list(Id.t);
let binders_from: (StaticsBase.Map.t, Id.t) => list(Id.t);
let stamp_below: (list(Id.t), Typ.t) => Typ.t;
