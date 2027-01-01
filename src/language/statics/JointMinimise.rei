let supplies: (SliceMap.t, JointProbe.probe, Ctx.t, TermBase.Typ.t) => bool;
let agrees: (SliceMap.t, SliceMap.t, JointProbe.probe) => bool;
let failing:
  (SliceMap.t, list(JointProbe.probe), Id.Set.t) =>
  list((JointProbe.probe, option(Typ.t)));
let satisfied: (SliceMap.t, list(JointProbe.probe), Id.Set.t) => bool;
let present: (SliceMap.t, Id.Set.t) => Id.Set.t;
type outcome = {
  omitted: Id.Set.t,
  present: Id.Set.t,
  minimal: list(Id.Set.t),
  exhaustive: bool,
  checks: int,
};
type descent = {
  omitted: Id.Set.t,
  checks: int,
  interrupted: option(Id.Set.t),
};
let descend:
  (
    ~stop: unit => bool=?,
    ~keep: Id.Set.t=?,
    ~tried: Id.Set.t=?,
    SliceMap.t,
    list(JointProbe.probe),
    Id.Set.t
  ) =>
  descent;
