type effort =
  | Min
  | Med
  | Max;
type mode =
  | Full
  | Minimal(effort);
type settings = {
  mode,
  monotonic: bool,
};
let default: settings;
let efforts: list(effort);
let modes: list(mode);
let monotone_by_construction: mode => bool;
let toggleable: mode => bool;
let monotonic: settings => bool;
let effort_name: effort => string;
let mode_name: mode => string;
let settings_name: settings => string;
type query = list(JointProbe.probe);
let find: (query, JointProbe.node) => TypSlice.t;
let normal: (SliceMap.t, query) => query;
let leq: (SliceMap.t, query, query) => bool;
let meet: (SliceMap.t, query, query) => query;
let same: (query, query) => bool;
let join: (SliceMap.t, query, query) => query;
type pending = {
  locked: Id.Set.t,
  tried: Id.Set.t,
};
type slice = {
  omitted: Id.Set.t,
  present: Id.Set.t,
  structural: Id.Set.t,
  pending: option(pending),
};
type step = {
  query,
  slice,
};
type t = {
  r: SliceMap.t,
  mutable settings,
  mutable current: option(step),
  mutable live: option(JointLive.state),
  budget: (unit, unit) => bool,
};
let create:
  (~settings: settings=?, ~budget: (unit, unit) => bool=?, SliceMap.t) => t;
let reset: t => unit;
let set_settings: (t, settings) => unit;
let of_omitted: (SliceMap.t, Id.Set.t) => slice;
let needed: slice => Id.Set.t;
let within: (slice, slice) => bool;
let valid: (t, query, slice) => bool;
let policy: settings => JointLive.policy;
let refine: (t, ~keep: Id.Set.t=?, ~tried: Id.Set.t=?, query, slice) => slice;
let sync: (t, query) => JointLive.state;
let union: (SliceMap.t, slice, slice) => slice;
let solve: (t, query) => slice;
let resume: (t, query, slice) => slice;
let solo: (t, JointProbe.probe) => slice;
let source_display:
  (~region: option(Id.Set.t), list(Id.t)) => list((Id.t, bool));
let candidates: (SliceMap.t, JointProbe.node, list(int)) => list(Id.t);
