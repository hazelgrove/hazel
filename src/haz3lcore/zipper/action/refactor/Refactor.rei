/* Public facade for the refactoring subsystem: everything outside this
   directory (web, tests) goes through these names. */
let roundtrip_settings: ExpToSegment.Settings.t;
let reparses_same: Language.Exp.t => bool;
let dedupe_healed: ref(int);
let eq_defs: (Language.Exp.t, Language.Exp.t) => bool;
type impl =
  RefactorBase.impl = {
    label: string,
    tooltip: string,
    prepare:
      (~info_map: Language.Statics.Map.t, ~target: Id.t, Language.Exp.t) =>
      option((Language.Exp.t, Id.t)),
  };
let impl: Action.refactor => impl;
/* Not used anywhere at present */
let all: list(Action.refactor);
/* Not used anywhere at present */
let applies:
  (
    Action.refactor,
    ~info_map: Language.Statics.Map.t,
    ~target: Id.t,
    Language.Exp.t
  ) =>
  bool;
let go:
  (
    ~settings: Language.CoreSettings.t,
    ~info_map: Language.Statics.Map.t,
    ~term: Language.Exp.t,
    Action.refactor,
    Zipper.t
  ) =>
  option(Zipper.t);
let menu_items:
  (~info_map: Language.Statics.Map.t, ~term: Language.Exp.t, Zipper.t) =>
  list((Action.refactor, string, string));
let gesture:
  (
    ~info_map: Language.Statics.Map.t,
    ~term: Language.Exp.t,
    Action.Gesture.t,
    Zipper.t
  ) =>
  option(Action.refactor);
let gesture_insist:
  (
    ~info_map: Language.Statics.Map.t,
    ~term: Language.Exp.t,
    Action.Gesture.t,
    Zipper.t
  ) =>
  option(Action.refactor);
let gesture_blockers:
  (~term: Language.Exp.t, Action.Gesture.t, Zipper.t) => list(Id.t);
module DragCandidate = RefactorDrag.DragCandidate;
let drag_candidates:
  (
    ~composites: bool=?,
    ~continuing: bool=?,
    ~info_map: Language.Statics.Map.t,
    ~term: Language.Exp.t,
    ~measured: Measured.t,
    ~shape_map: Id.Map.t(Util.ProjectorShape.t)=?,
    ~push: bool,
    ~target: Id.t,
    ~shard: option(int),
    unit
  ) =>
  list(DragCandidate.t);
let same_drag_kind: (Action.refactor, Action.refactor) => bool;
let go_path:
  (
    ~settings: Language.CoreSettings.t,
    ~info_map: Language.Statics.Map.t,
    ~term: Language.Exp.t,
    list((Action.refactor, Id.t)),
    Zipper.t
  ) =>
  option(Zipper.t);
let next_rung:
  (
    ~settings: Language.CoreSettings.t,
    ~info_map: Language.Statics.Map.t,
    ~root: Language.Exp.t,
    ~shape_map: Id.Map.t(ProjectorCore.Shape.t)=?,
    ~push: bool,
    ~family: Action.refactor,
    ~held: (Id.t, option(int)),
    DragCandidate.t
  ) =>
  option((DragCandidate.t, (Id.t, option(int))));
type held = RefactorDrag.held;
let held_piece: (~target: Id.t, Language.Exp.t) => held;
let path_emerge_source:
  (
    ~info_map: Language.Statics.Map.t,
    ~term: Language.Exp.t,
    Action.refactor,
    Id.t
  ) =>
  list(Id.t);
let path_merge_target:
  (
    ~info_map: Language.Statics.Map.t,
    ~term: Language.Exp.t,
    Action.refactor,
    Id.t
  ) =>
  (list(Id.t), list(Id.t));
let gesture_merge_target:
  (
    ~info_map: Language.Statics.Map.t,
    ~term: Language.Exp.t,
    Action.Gesture.t,
    Zipper.t
  ) =>
  (list(Id.t), list(Id.t));
let refactor_merge_target:
  (
    ~info_map: Language.Statics.Map.t,
    ~term: Language.Exp.t,
    Action.refactor,
    Zipper.t
  ) =>
  (list(Id.t), list(Id.t));
let gesture_emerge_source:
  (
    ~info_map: Language.Statics.Map.t,
    ~term: Language.Exp.t,
    Action.Gesture.t,
    Zipper.t
  ) =>
  list(Id.t);
let refactor_emerge_source:
  (
    ~info_map: Language.Statics.Map.t,
    ~term: Language.Exp.t,
    Action.refactor,
    Zipper.t
  ) =>
  list(Id.t);
