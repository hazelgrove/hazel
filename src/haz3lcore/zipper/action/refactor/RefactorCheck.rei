/* The statics check a prepared transform must pass before it is accepted. */
let enabled: ref(bool);
let preserves:
  (
    ~settings: Language.CoreSettings.t,
    ~info_map: Language.Statics.Map.t,
    ~before: Language.Exp.t,
    Language.Exp.t
  ) =>
  bool;
