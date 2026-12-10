let tuple_example_1: ExplainThisForm.example;
let tuple_example_2: ExplainThisForm.example;
let tuple_example_labeled_1: ExplainThisForm.example;
let tuple_example_labeled_2: ExplainThisForm.example;
let tuple_example_labeled_3: ExplainThisForm.example;
let tuple_exp_id: ExplainThisForm.form_id;
let tuple_exp_comma: Haz3lcore.Piece.t;
let tuple_exp_form: list(Haz3lcore.Piece.t);
let tuple_exp_explanation: (~n: int) => string;
let tuple_exp: (~n: int) => ExplainThisForm.form;
let tuple_exp_size2_coloring_ids:
  (~exp1_id: Haz3lcore.Id.t, ~exp2_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let tuple_exp_size2_id: ExplainThisForm.form_id;
let tuple_exp_size2_comma: Haz3lcore.Piece.t;
let tuple_exp_size2_form: list(Haz3lcore.Piece.t);
let tuple_exp_size2:
  (~exp1_id: Haz3lcore.Id.t, ~exp2_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let exp1: Haz3lcore.Piece.t;
let exp2: Haz3lcore.Piece.t;
let exp3: Haz3lcore.Piece.t;
let tuple_exp_size3_coloring_ids:
  (
    ~exp1_id: Haz3lcore.Id.t,
    ~exp2_id: Haz3lcore.Id.t,
    ~exp3_id: Haz3lcore.Id.t
  ) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let tuple_exp_size3_id: ExplainThisForm.form_id;
let tuple_exp_size3_comma: Haz3lcore.Piece.t;
let tuple_exp_size3_form: list(Haz3lcore.Piece.t);
let tuple_exp_size3:
  (
    ~exp1_id: Haz3lcore.Id.t,
    ~exp2_id: Haz3lcore.Id.t,
    ~exp3_id: Haz3lcore.Id.t
  ) =>
  ExplainThisForm.form;
let exp_x: Haz3lcore.Piece.t;
let exp_y: Haz3lcore.Piece.t;
let tuple_extension_exp_coloring_ids:
  (~x_id: Haz3lcore.Id.t, ~y_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let tuple_extension_exp_form: list(Haz3lcore.Piece.t);
let tuple_extension_exp:
  (~x_id: Haz3lcore.Id.t, ~y_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let tuple_extensions:
  (~x_id: Haz3lcore.Id.t, ~y_id: Haz3lcore.Id.t) => ExplainThisForm.group;
let tuples: (~n: int) => ExplainThisForm.group;
let tuples2:
  (~exp1_id: Haz3lcore.Id.t, ~exp2_id: Haz3lcore.Id.t, ~n: int) =>
  ExplainThisForm.group;
let tuples3:
  (
    ~exp1_id: Haz3lcore.Id.t,
    ~exp2_id: Haz3lcore.Id.t,
    ~exp3_id: Haz3lcore.Id.t,
    ~n: int
  ) =>
  ExplainThisForm.group;
