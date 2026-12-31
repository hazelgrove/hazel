let try_transform:
  (Zipper.t, Segment.t => option(Segment.t)) => option(Zipper.t);
let transform: (Zipper.t, Segment.t => Segment.t) => Zipper.t;
let return_goal:
  (~before: Relatives.t, ~caret: CaretBase.t, Zipper.t) => option(Action.goal);
