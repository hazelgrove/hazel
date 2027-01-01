type result = {
  model: CodeWithStatics.Model.t,
  changed: bool,
};
let remove_all: CodeWithStatics.Model.t => result;
let fold_cycle:
  (
    ~info_map: Language.Statics.Map.t,
    Language.Id.t,
    CodeWithStatics.Model.t
  ) =>
  result;
let apply_type_slice:
  (
    ~merge: bool=?,
    ~info_map: Language.Statics.Map.t,
    CodeWithStatics.Model.t
  ) =>
  result;
type cause = {
  program: Haz3lcore.Base.segment,
  mode: bool,
  settings: Language.JointExplain.settings,
  pinned: list((Language.Id.t, list(Haz3lcore.TypeProj.probe))),
};
type applied = {
  omitted: Language.Id.Set.t,
  info_map: Language.Statics.Map.t,
  cause,
};
let applied: ref(option(applied));
let needs_folding: (Haz3lcore.ZipperBase.t, Language.Statics.Map.t) => bool;
type shape = list(list(Language.Id.t));
let settled: Haz3lcore.ZipperBase.t => unit;
let changed_by_hand: Haz3lcore.Base.segment => bool;
let reset: unit => unit;
