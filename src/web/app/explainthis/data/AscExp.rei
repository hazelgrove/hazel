let ascription_example_1: ExplainThisForm.example;
let ascription_example_2: ExplainThisForm.example;
let ascription_example_3: ExplainThisForm.example;
let e: Haz3lcore.Piece.t;
let typ: Haz3lcore.Piece.t;
let ascription_coloring_ids:
  (~exp_id: Haz3lcore.Id.t, ~typ_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let ascription:
  (~exp_id: Haz3lcore.Id.t, ~typ_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let ascriptions:
  (~exp_id: Haz3lcore.Id.t, ~typ_id: Haz3lcore.Id.t) => ExplainThisForm.group;
