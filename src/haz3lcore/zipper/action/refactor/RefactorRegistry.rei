/* The refactoring registry, the applicability gate, and how to run one. */
let impl: Action.refactor => RefactorBase.impl;
let all: list(Action.refactor);
let applies:
  (
    Action.refactor,
    ~info_map: Language.Statics.Map.t,
    ~target: Id.t,
    Language.Exp.t
  ) =>
  bool;
let statics_of:
  (
    ~settings: Language.CoreSettings.t,
    ~info_map: Language.Statics.Map.t,
    ~root: Language.Exp.t,
    Language.Exp.t
  ) =>
  Language.Statics.Map.t;
let go:
  (
    ~settings: Language.CoreSettings.t,
    ~info_map: Language.Statics.Map.t,
    ~term: Language.Exp.t,
    Action.refactor,
    Zipper.t
  ) =>
  option(Zipper.t);
let moves_line: Action.refactor => bool;
let value_line: (~target: Id.t, Language.Exp.t) => option(Language.Exp.t);
let merge_target:
  (
    ~info_map: Language.Statics.Map.t,
    ~target: Id.t,
    Action.refactor,
    Language.Exp.t
  ) =>
  (list(Id.t), list(Id.t));
let feed_copies:
  (
    ~feed_pref: bool=?,
    ~info_map: Language.Statics.Map.t,
    ~target: Id.t,
    Language.Exp.t,
    Language.Exp.t
  ) =>
  list((Id.t, Id.t));
let step_target: (Action.refactor, Id.t, Language.Exp.t) => Id.t;
let go_path:
  (
    ~settings: Language.CoreSettings.t,
    ~info_map: Language.Statics.Map.t,
    ~term: Language.Exp.t,
    list((Action.refactor, Id.t)),
    Zipper.t
  ) =>
  option(Zipper.t);
