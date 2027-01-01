type node = (Id.t, Slicer.side);
type probe = {
  id: Id.t,
  side: Slicer.side,
  query: TypSlice.t,
};
let key: probe => node;
let with_argument_gaps: (Ctx.t, Typ.t) => Typ.t;
let only_known: (Ctx.t, Typ.t) => Typ.t;
let supplies: (SliceMap.t, probe, Ctx.t, Typ.t) => bool;
let agrees: (SliceMap.t, SliceMap.t, probe) => bool;
let retyped: (SliceMap.t, Id.Set.t) => option(SliceMap.t);
let failing_in:
  (SliceMap.t, list(probe), option(SliceMap.t)) =>
  list((probe, option(Typ.t)));
let failing:
  (SliceMap.t, list(probe), Id.Set.t) => list((probe, option(Typ.t)));
let satisfied: (SliceMap.t, list(probe), Id.Set.t) => bool;
