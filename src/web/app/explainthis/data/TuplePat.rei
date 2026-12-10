let tuple_pat_id: ExplainThisForm.form_id;
let tuple_pat_comma: Haz3lcore.Piece.t;
let tuple_pat_form: list(Haz3lcore.Piece.t);
let tuple_pat_explanation: (~n: int) => string;
let tuple_pat: (~n: int) => ExplainThisForm.form;
let tuple_pat_size2_coloring_ids:
  (~elem1_id: Haz3lcore.Id.t, ~elem2_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let tuple_pat_size2_id: ExplainThisForm.form_id;
let tuple_pat_size2_comma: Haz3lcore.Piece.t;
let tuple_pat_size2_form: list(Haz3lcore.Piece.t);
let tuple_pat_size2:
  (~elem1_id: Haz3lcore.Id.t, ~elem2_id: Haz3lcore.Id.t) =>
  ExplainThisForm.form;
let pat1: Haz3lcore.Piece.t;
let pat2: Haz3lcore.Piece.t;
let pat3: Haz3lcore.Piece.t;
let tuple_pat_size3_coloring_ids:
  (
    ~elem1_id: Haz3lcore.Id.t,
    ~elem2_id: Haz3lcore.Id.t,
    ~elem3_id: Haz3lcore.Id.t
  ) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let tuple_pat_size3_id: ExplainThisForm.form_id;
let tuple_pat_size3_comma: Haz3lcore.Piece.t;
let tuple_pat_size3_form: list(Haz3lcore.Piece.t);
let tuple_pat_size3:
  (
    ~elem1_id: Haz3lcore.Id.t,
    ~elem2_id: Haz3lcore.Id.t,
    ~elem3_id: Haz3lcore.Id.t
  ) =>
  ExplainThisForm.form;
let tuple: (~n: int) => ExplainThisForm.group;
let tuple2:
  (~elem1_id: Haz3lcore.Id.t, ~elem2_id: Haz3lcore.Id.t, ~n: int) =>
  ExplainThisForm.group;
let tuple3:
  (
    ~elem1_id: Haz3lcore.Id.t,
    ~elem2_id: Haz3lcore.Id.t,
    ~elem3_id: Haz3lcore.Id.t,
    ~n: int
  ) =>
  ExplainThisForm.group;
