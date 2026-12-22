/* Keyboard-gesture front-end. */
let gesture_blockers:
  (~term: Language.Exp.t, Action.Gesture.t, Zipper.t) => list(Id.t);
let gesture:
  (
    ~info_map: Language.Statics.Map.t,
    ~term: Language.Exp.t,
    Action.Gesture.t,
    Zipper.t
  ) =>
  option(Action.refactor);
let gesture_options:
  (
    ~info_map: Language.Statics.Map.t,
    ~term: Language.Exp.t,
    ~target: Id.t,
    ~shard: option(int),
    Action.Gesture.t
  ) =>
  list(Action.refactor);
let gesture_insist:
  (
    ~info_map: Language.Statics.Map.t,
    ~term: Language.Exp.t,
    Action.Gesture.t,
    Zipper.t
  ) =>
  option(Action.refactor);
