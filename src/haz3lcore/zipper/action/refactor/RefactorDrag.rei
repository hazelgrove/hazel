/* Pointer/drag front-end: what the grabbed piece can become, and where. */
let emerge_source:
  (
    ~info_map: Language.Statics.Map.t,
    ~target: Id.t,
    Action.refactor,
    Language.Exp.t
  ) =>
  list(Id.t);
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
module DragCandidate: {
  type frame = {
    shift_from: int,
    shift_rows: int,
    scroll_rows: int,
  };
  let no_frame: frame;
  let frame_point: (frame, Measured.Point.t) => Measured.Point.t;
  type t = {
    kind: Action.refactor,
    at: Id.t,
    label: string,
    current: Measured.Point.t,
    target: Measured.Point.t,
    frame,
    emerge: list((Id.t, Id.t)),
    absorb: list((Id.t, Id.t)),
    term: Language.Exp.t,
    focus: Id.t,
    segment: Segment.t,
    measured: Measured.t,
  };
};
type held = {
  tile: Id.t,
  own: list(Id.t),
  tokens: list(Id.t),
  line: bool,
};
let held_piece: (~target: Id.t, Language.Exp.t) => held;
let drag_candidates:
  (
    ~composites: bool=?,
    ~continuing: bool=?,
    ~info_map: Language.Statics.Map.t,
    ~term: Language.Exp.t,
    ~measured: Measured.t,
    ~shape_map: Id.Map.t(ProjectorCore.Shape.t)=?,
    ~push: bool,
    ~target: Id.t,
    ~shard: option(int),
    unit
  ) =>
  list(DragCandidate.t);
let same_kind: (Action.refactor, Action.refactor) => bool;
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
