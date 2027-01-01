type entry = {
  id: Language.Id.t,
  side: Language.Slicer.side,
  pinned: bool,
  folds: list(Language.TypFold.t),
};
type trial = {
  base: Language.JointExplain.query,
  probe: Language.JointProbe.probe,
  tried: Language.JointExplain.t,
  slice: Language.JointExplain.slice,
};
type live = {
  map: Language.Statics.Map.t,
  r: Language.SliceMap.t,
  mutable ex: Language.JointExplain.t,
  mutable solved:
    option((Language.JointExplain.query, Language.JointExplain.slice)),
  solos:
    Stdlib.Hashtbl.t(
      (Language.JointProbe.node, Language.TypSlice.t),
      Language.JointExplain.slice,
    ),
  mutable trial: option(trial),
  mutable parts:
    list(
      (
        Language.JointExplain.slice,
        Language.JointProbe.probe,
        Language.JointExplain.slice,
      ),
    ),
  mutable demand:
    option((Language.JointExplain.query, Language.JointLive.state)),
};
let live: ref(option(live));
let settings: ref(Language.JointExplain.settings);
let fold_mode: ref(bool);
let hovered: ref(option(Language.JointProbe.node));
let cursor: ref(option(Language.Id.t));
let released: ref(list(Language.JointProbe.node));
let release: list(Language.JointProbe.node) => unit;
let set_cursor: option(Language.Id.t) => unit;
let rerender: ref(unit => unit);
let entries: (Haz3lcore.ZipperBase.t, Language.Statics.Map.t) => list(entry);
let key: entry => Language.JointProbe.node;
let ids_of: Language.Statics.Map.t => list(Language.Id.t);
let solo: (live, Language.JointProbe.probe) => Language.JointExplain.slice;
type view = {
  l: live,
  es: list(entry),
  pinned: Language.JointExplain.query,
  slice: option(Language.JointExplain.slice),
};
let current: (Haz3lcore.ZipperBase.t, Language.Statics.Map.t) => option(view);
let has_probes: Haz3lcore.ZipperBase.t => bool;
let omitted:
  (Haz3lcore.ZipperBase.t, Language.Statics.Map.t) => Language.Id.Set.t;
let is_hovered: entry => bool;
let shown_tiles:
  (Language.Statics.Map.t, Language.Id.Set.t, Haz3lcore.Base.segment) =>
  list(Language.Id.t);
let shown:
  (
    Haz3lcore.ZipperBase.t,
    Language.Statics.Map.t,
    Language.JointExplain.slice
  ) =>
  list(Language.Id.t);
let term_at: (Language.Statics.Map.t, Language.Id.t) => Language.Id.t;
let side_class: Language.Slicer.side => string;
let term_mark:
  (Haz3lcore.ZipperBase.t, Language.Statics.Map.t, Language.Id.t) =>
  option((list(string), list(string)));
let highlight_class:
  (Haz3lcore.ZipperBase.t, Language.Statics.Map.t) => list(string);
type need = {
  kept: Language.Id.Set.t,
  needed: Language.Id.Set.t,
};
let highlights:
  (Haz3lcore.ZipperBase.t, Language.Statics.Map.t) =>
  list((Language.Id.t, list(string)));
let sources:
  (
    Haz3lcore.ZipperBase.t,
    Language.Statics.Map.t,
    Language.JointProbe.node,
    list(int)
  ) =>
  list(Language.Id.t);
let region:
  (Haz3lcore.ZipperBase.t, Language.Statics.Map.t) =>
  option(Language.Id.Set.t);
let held: ref(list((Language.Id.t, string)));
let hold: list((Language.Id.t, string)) => unit;
let faded:
  (Haz3lcore.ZipperBase.t, Language.Statics.Map.t, Language.Id.t) => bool;
let core_type: (Language.JointProbe.node, Language.Typ.t) => Language.Typ.t;
let tint_of:
  (Language.Typ.t, list((Language.Id.t, string)), list(int)) =>
  option(string);
let looks: (Haz3lcore.ZipperBase.t, Language.Statics.Map.t) => unit;
let set_hover: option(Language.JointProbe.node) => unit;
let editor: ref(option((Haz3lcore.ZipperBase.t, Language.Statics.Map.t)));
let probe: ref(Haz3lcore.Action.probe => Ui_effect.t(unit));
let class_here: unit => list(string);
let entry_at: Language.JointProbe.node => option(entry);
let sources_here:
  (Language.JointProbe.node, list(int)) => list(Language.Id.t);
let used_here: Language.JointProbe.node => option(Language.TypSlice.t);
let probe_shape:
  (Language.Typ.t, list(Language.TypFold.t)) =>
  (option(Language.TypSlice.t), list(Language.TypFold.t));
let conflicting: Language.Info.t => list(Language.Typ.source);
let error_probes:
  Language.Id.t =>
  option(
    list(
      (
        Language.Id.t,
        Language.Slicer.side,
        option((bool, list(Language.TypFold.t))),
      ),
    ),
  );
let error_shown: Language.Id.t => bool;
