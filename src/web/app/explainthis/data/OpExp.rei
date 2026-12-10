let int_unary_minus_ex: ExplainThisForm.example;
let int_plus_ex: ExplainThisForm.example;
let int_minus_ex: ExplainThisForm.example;
let int_times_ex: ExplainThisForm.example;
let int_power_ex: ExplainThisForm.example;
let int_divide_ex: ExplainThisForm.example;
let int_lt1_ex: ExplainThisForm.example;
let int_lt2_ex: ExplainThisForm.example;
let int_lte1_ex: ExplainThisForm.example;
let int_lte2_ex: ExplainThisForm.example;
let int_lte3_ex: ExplainThisForm.example;
let int_gt1_ex: ExplainThisForm.example;
let int_gt2_ex: ExplainThisForm.example;
let int_gte1_ex: ExplainThisForm.example;
let int_gte2_ex: ExplainThisForm.example;
let int_gte3_ex: ExplainThisForm.example;
let poly_eq1_ex: ExplainThisForm.example;
let poly_eq2_ex: ExplainThisForm.example;
let poly_neq1_ex: ExplainThisForm.example;
let poly_neq2_ex: ExplainThisForm.example;
let float_plus_ex: ExplainThisForm.example;
let float_minus_ex: ExplainThisForm.example;
let float_times_ex: ExplainThisForm.example;
let float_power_ex: ExplainThisForm.example;
let float_divide_ex: ExplainThisForm.example;
let float_lt1_ex: ExplainThisForm.example;
let float_lt2_ex: ExplainThisForm.example;
let float_lte1_ex: ExplainThisForm.example;
let float_lte2_ex: ExplainThisForm.example;
let float_lte3_ex: ExplainThisForm.example;
let float_gt1_ex: ExplainThisForm.example;
let float_gt2_ex: ExplainThisForm.example;
let float_gte1_ex: ExplainThisForm.example;
let float_gte2_ex: ExplainThisForm.example;
let float_gte3_ex: ExplainThisForm.example;
let float_eq1_ex: ExplainThisForm.example;
let float_eq2_ex: ExplainThisForm.example;
let bool_and1_ex: ExplainThisForm.example;
let bool_and2_ex: ExplainThisForm.example;
let bool_or1_ex: ExplainThisForm.example;
let bool_or2_ex: ExplainThisForm.example;
let unop_exp_coloring_ids:
  (Haz3lcore.Id.t, ~exp_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let unop_explanation:
  (~exp_id: Haz3lcore.Id.t, Stdlib.format(string => string, unit, string)) =>
  string;
let bool_unary_not_exp_coloring_ids:
  (~exp_id: Haz3lcore.Id.t) => list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let bool_unary_not_exp: (~exp_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let e: Haz3lcore.Piece.t;
let int_unary_minus_exp_coloring_ids:
  (~exp_id: Haz3lcore.Id.t) => list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let int_unary_minus_exp: (~exp_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let binop_exp_coloring_ids:
  (
    Haz3lcore.Id.t,
    Haz3lcore.Id.t,
    ~left_id: Haz3lcore.Id.t,
    ~right_id: Haz3lcore.Id.t
  ) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let binop_explanation:
  (
    ~left_id: Haz3lcore.Id.t,
    ~right_id: Haz3lcore.Id.t,
    Stdlib.format((string, string) => string, unit, string)
  ) =>
  string;
let int_plus_exp_coloring_ids:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let int_plus_exp:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let int_minus_exp_coloring_ids:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let int_minus_exp:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let int_times_exp_coloring_ids:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let int_times_exp:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let int_power_exp_coloring_ids:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let int_power_exp:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let int_divide_exp_coloring_ids:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let int_divide_exp:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let int_lt_exp_coloring_ids:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let int_lt_exp:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let int_lte_exp_coloring_ids:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let int_lte_exp:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let int_gt_exp_coloring_ids:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let int_gt_exp:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let int_gte_exp_coloring_ids:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let int_gte_exp:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let poly_eq_exp_coloring_ids:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let poly_eq_exp:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let poly_neq_exp_coloring_ids:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let poly_neq_exp:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let float_plus_exp_coloring_ids:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let float_plus_exp:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let float_minus_exp_coloring_ids:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let float_minus_exp:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let float_times_exp_coloring_ids:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let float_times_exp:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let float_power_exp_coloring_ids:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let float_power_exp:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let float_divide_exp_coloring_ids:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let float_divide_exp:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let float_lt_exp_coloring_ids:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let float_lt_exp:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let float_lte_exp_coloring_ids:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let float_lte_exp:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let float_gt_exp_coloring_ids:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let float_gt_exp:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let float_gte_exp_coloring_ids:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let float_gte_exp:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let float_eq_exp_coloring_ids:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let float_eq_exp:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let float_neq_exp_coloring_ids:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let float_neq_exp:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let bool_and_exp_coloring_ids:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let bool_and_exp:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let bool_or_exp_coloring_ids:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let bool_or_exp:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let exp1: Haz3lcore.Piece.t;
let exp2: Haz3lcore.Piece.t;
let str_concat_exp_coloring_ids:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let str_concat_exp:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let bool_un_not: (~exp_id: Haz3lcore.Id.t) => ExplainThisForm.group;
let int_un_minus: (~exp_id: Haz3lcore.Id.t) => ExplainThisForm.group;
let int_plus:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  ExplainThisForm.group;
let int_minus:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  ExplainThisForm.group;
let int_times:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  ExplainThisForm.group;
let int_power:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  ExplainThisForm.group;
let int_divide:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  ExplainThisForm.group;
let int_less_than:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  ExplainThisForm.group;
let int_less_than_equal:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  ExplainThisForm.group;
let int_greater_than:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  ExplainThisForm.group;
let int_greater_than_equal:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  ExplainThisForm.group;
let float_plus:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  ExplainThisForm.group;
let float_minus:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  ExplainThisForm.group;
let float_times:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  ExplainThisForm.group;
let float_power:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  ExplainThisForm.group;
let float_divide:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  ExplainThisForm.group;
let float_less_than:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  ExplainThisForm.group;
let float_less_than_equal:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  ExplainThisForm.group;
let float_greater_than:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  ExplainThisForm.group;
let float_greater_than_equal:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  ExplainThisForm.group;
let float_equal:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  ExplainThisForm.group;
let float_not_equal:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  ExplainThisForm.group;
let bool_and:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  ExplainThisForm.group;
let bool_or:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  ExplainThisForm.group;
let string_concat:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  ExplainThisForm.group;
let poly_equal:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  ExplainThisForm.group;
let poly_not_equal:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  ExplainThisForm.group;
