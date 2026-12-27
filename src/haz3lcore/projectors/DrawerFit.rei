let shape: (Util.Id.Map.t(int), Util.Id.t) => Util.ProjectorShape.t;
let fit:
  (~counted: Util.Id.Map.t(int), ~measured: Util.Id.Map.t(int)) =>
  Util.Id.Map.t(int);
