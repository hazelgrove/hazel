type node = JointProbe.node;
type probe =
  JointProbe.probe = {
    id: Id.t,
    side: Slicer.side,
    query: TypSlice.t,
  };
type policy =
  | Full
  | Additive
  | Explored
  | Refined;
type ordered = {
  order: list(int),
  held: list(int),
  own: list(TypSlice.t),
  carry: list(TypSlice.t),
};
type signature =
  | Everywhere
  | Ordered(ordered);
type orders = list((Id.t, signature));
type event =
  | Note(node, TypSlice.t)
  | Child(node, TypSlice.t);
type entry = {
  asked: TypSlice.t,
  out: Slicer.out,
  log: list(event),
  orders,
};
type contribution = {
  demand: Stdlib.Hashtbl.t(node, TypSlice.t),
  kept: Id.Set.t,
  asked_ids: Id.Set.t,
  hosting: lazy_t(Id.Set.t),
  orders,
  context: list((Id.t, TypSlice.t)),
};
type facts = {
  is_module: lazy_t(Typ.t => bool),
  is_any_module: lazy_t(Typ.t => bool),
  is_unexpected_module: lazy_t(Typ.t => bool),
  mutable signings: option(lazy_t(list(SliceMap.signing))),
  untyped_items: lazy_t(list((Id.t, Id.Set.t))),
  exports: lazy_t(Id.Map.t(Id.t)),
  definitions: lazy_t(SliceMap.definitions),
  own_typings: lazy_t(list(SliceMap.own_typing)),
  joint_recursions: lazy_t(Id.Map.t(list(Id.t))),
  circular_arms: Stdlib.Hashtbl.t((Id.t, Id.t), bool),
  quantifiers: lazy_t(list(SliceMap.quantifier)),
  mutable shifted_entries: option(lazy_t(list(SliceMap.shifted))),
  checked_labels: lazy_t(list(SliceMap.checked_label)),
  shared_arities: lazy_t(list(SliceMap.shared_arity)),
  label_evidence: lazy_t(list(SliceMap.label_evidence)),
  written_labels: lazy_t(list((Id.t, Id.t))),
  written: lazy_t(Id.Set.t),
  last_retyped: ref(list((Id.Set.t, option(SliceMap.t)))),
  alone: Stdlib.Hashtbl.t((node, string), Id.Set.t),
};
type state = {
  r: SliceMap.t,
  is_module: lazy_t(Typ.t => bool),
  is_any_module: lazy_t(Typ.t => bool),
  is_unexpected_module: lazy_t(Typ.t => bool),
  signings: lazy_t(list(SliceMap.signing)),
  untyped_items: lazy_t(list((Id.t, Id.Set.t))),
  exports: lazy_t(Id.Map.t(Id.t)),
  definitions: lazy_t(SliceMap.definitions),
  own_typings: lazy_t(list(SliceMap.own_typing)),
  joint_recursions: lazy_t(Id.Map.t(list(Id.t))),
  circular_arms: Stdlib.Hashtbl.t((Id.t, Id.t), bool),
  quantifiers: lazy_t(list(SliceMap.quantifier)),
  shifted_entries: lazy_t(list(SliceMap.shifted)),
  checked_labels: lazy_t(list(SliceMap.checked_label)),
  shared_arities: lazy_t(list(SliceMap.shared_arity)),
  label_evidence: lazy_t(list(SliceMap.label_evidence)),
  written_labels: lazy_t(list((Id.t, Id.t))),
  written: lazy_t(Id.Set.t),
  mutable closed: option((Id.Set.t, Id.Set.t)),
  last_retyped: ref(list((Id.Set.t, option(SliceMap.t)))),
  alone: Stdlib.Hashtbl.t((node, string), Id.Set.t),
  mutable policy,
  memo: Stdlib.Hashtbl.t(node, list(entry)),
  mutable probes: list(probe),
  contrib: Stdlib.Hashtbl.t(node, contribution),
  counts: Stdlib.Hashtbl.t(Id.t, int),
  arms: Stdlib.Hashtbl.t(Id.t, list(Id.t)),
  stamps: Stdlib.Hashtbl.t((Id.t, int), int),
  mutable clock: int,
  mutable steps: int,
  mutable rounds: int,
  mutable converged: bool,
  observe: node => unit,
  override: node => option(Slicer.fn),
  repairs: bool,
};
let key: probe => node;
let ctx: (state, Id.t) => Ctx.t;
let whole: (SliceMap.t, node) => TypSlice.t;
let slice_of_typ: Typ.t => TypSlice.t;
let to_typ: (SliceMap.t, node, TypSlice.t) => Typ.t;
let demand_in: (contribution, node) => TypSlice.t;
let is_circular: (state, Id.t, Id.t) => bool;
type frame = {
  log: ref(list(event)),
  seen: ref(orders),
  cut: ref(list((node, string))),
};
let frame: unit => frame;
let settle: state => unit;
let pin: (state, probe) => unit;
let unpin: (state, node) => unit;
let copy: state => state;
let create:
  (
    ~policy: policy=?,
    ~observe: node => unit=?,
    ~override: node => option(Slicer.fn)=?,
    ~repairs: bool=?,
    SliceMap.t
  ) =>
  state;
type meeting_leaf =
  | Tuple_leaf({plain_shown: bool})
  | Module_leaf
  | Other_leaf({unlabelled_entries: bool});
let label_evidence: (~written: bool, state, Id.Set.t) => Id.Set.t;
let deciding_labels: state => Id.Set.t;
let lifted_at: (state, Id.t) => option((Id.t, Typ.t));
let label_choices: (state, Id.Set.t) => Id.Set.t;
let quantified_alike_in: (state, Id.Set.t) => Id.Set.t;
let kept: state => Id.Set.t;
let asked: state => Id.Set.t;
let omitted: state => Id.Set.t;
let contribution: (state, node) => option(contribution);
let joint_demand: (state, node) => TypSlice.t;
type share = {
  own: Id.Set.t,
  shared: Id.Set.t,
};
let hover: (state, node) => share;
