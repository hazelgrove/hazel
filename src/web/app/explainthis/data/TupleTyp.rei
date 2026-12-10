let tuple_typ_id: ExplainThisForm.form_id;
let tuple_typ_comma: Haz3lcore.Piece.t;
let tuple_typ_form: list(Haz3lcore.Piece.t);
let tuple_typ_explanation: (~n: int) => string;
let tuple_typ: (~n: int) => ExplainThisForm.form;
let tuple0_typ: ExplainThisForm.form;
let tuple2_typ_coloring_ids:
  (~elem1_id: Haz3lcore.Id.t, ~elem2_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let tuple2_typ_id: ExplainThisForm.form_id;
let tuple2_typ_comma: Haz3lcore.Piece.t;
let tuple2_typ_form: list(Haz3lcore.Piece.t);
let tuple2_typ:
  (~elem1_id: Haz3lcore.Id.t, ~elem2_id: Haz3lcore.Id.t) =>
  ExplainThisForm.form;
let typ_elem1: Haz3lcore.Piece.t;
let typ_elem2: Haz3lcore.Piece.t;
let typ_elem3: Haz3lcore.Piece.t;
let tuple3_typ_coloring_ids:
  (
    ~elem1_id: Haz3lcore.Id.t,
    ~elem2_id: Haz3lcore.Id.t,
    ~elem3_id: Haz3lcore.Id.t
  ) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let tuple3_typ_id: ExplainThisForm.form_id;
let tuple3_typ_comma: Haz3lcore.Piece.t;
let tuple3_typ_form: list(Haz3lcore.Piece.t);
let tuple3_typ:
  (
    ~elem1_id: Haz3lcore.Id.t,
    ~elem2_id: Haz3lcore.Id.t,
    ~elem3_id: Haz3lcore.Id.t
  ) =>
  ExplainThisForm.form;
let tuple: (~n: int) => ExplainThisForm.group;
let tuple0: ExplainThisForm.group;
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
